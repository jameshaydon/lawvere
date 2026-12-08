#!/usr/bin/env python3
"""scripts/differential-check.py [--seed N] [--files N] [--jobs N] [--time S] [--keep DIR]

A standing differential check of the prover. It generates small source files, seeded and
reproducible, over the forms the examples use: records, variants and the booleans, naturals and
lists as data types with folds and map, arrows in a context, exponentials, limits and colimits of
diagrams with edges (with cones and cocones that owe), models in place and declared, sketches with
laws, and admission. Each statement is built with its meaning: the generator evaluates both sides
at every value of the source (or at a model of a sketch with laws that it holds), so it knows which
statements are false. Each file is proved with samples and with --no-samples, and the check fails if

- a statement the generator knows to be false is proved (other than with an admitted one);
- a statement refuted by a sample is proved without samples (other than with an admitted one);
- a canary, a statement false by construction in every generated sketch, is proved.

One form, inplace-instance-owner, has an instance in place inside a law-dependent definition, which
must be read in the caller's scope: the check fails on a prover that reads it elsewhere. A run at a limit counts as neither proved nor refuted. It prints how many statements of each form,
how many the generator knows false, and what each run said.
"""
import argparse, os, random, re, subprocess, sys, tempfile, time
from concurrent.futures import ThreadPoolExecutor

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))

HEADER = """(alias B (variant (false (record)) (true (record))))
(data N () (variant (zero (record)) (succ N)))
(data List (X) (variant (nil (record)) (cons (record (head X) (tail (List X))))))
(def tt (-> (record) B) true.)
(def ff (-> (record) B) false.)
(def not (-> B B) (cases (false true.) (true false.)))
(def and (-> (tuple B B) B) (seq (tupling (1 .2) (2 .1)) (run (cases (true ask) (false (seq (tupling) false.))))))
(def xor (-> (tuple B B) B) (seq (tupling (1 .2) (2 .1)) (run (cases (true (seq ask not)) (false ask)))))
"""

TY = {"U": "(record)", "B": "B", "P": "(tuple B B)"}
VALUES = {"U": [()], "B": [False, True], "P": [(a, b) for a in (False, True) for b in (False, True)]}


class Gen:
    """Random closed arrows over the unit, the booleans and pairs of them, each with its meaning."""

    def __init__(self, rng):
        self.rng = rng

    def base(self, src, tgt):
        r = []
        if src == tgt:
            r.append(("id", lambda x: x))
        if (src, tgt) == ("B", "B"):
            r.append(("not", lambda x: not x))
        if tgt == "U":
            r.append(("(tupling)", lambda x: ()))
        if (src, tgt) == ("U", "B"):
            r += [("tt", lambda u: True), ("ff", lambda u: False)]
        if src != "U" and tgt == "B":
            r += [("(seq (tupling) tt)", lambda x: True), ("(seq (tupling) ff)", lambda x: False)]
        if (src, tgt) == ("P", "B"):
            r += [(".1", lambda p: p[0]), (".2", lambda p: p[1]), ("xor", lambda p: p[0] != p[1]),
                  ("and", lambda p: p[0] and p[1])]
        if (src, tgt) == ("P", "P"):
            r.append(("(tupling (1 .2) (2 .1))", lambda p: (p[1], p[0])))
        return r

    def arrow(self, src, tgt, depth=2):
        rng = self.rng
        options = []
        b = self.base(src, tgt)
        if b:
            options.append("base")
        if depth > 0:
            options += ["seq", "seq"]
            if tgt == "P":
                options.append("tupling")
            if src == "B":
                options.append("cases")
        if depth <= 0:
            # every source has a base arrow into B, and P is a pair of them
            kind = "base" if b else "tupling"
        else:
            kind = rng.choice(options)
        if kind == "base":
            return rng.choice(b)
        if kind == "tupling":
            (f, fm), (g, gm) = self.arrow(src, "B", max(depth - 1, 0)), self.arrow(src, "B", max(depth - 1, 0))
            return (f"(tupling (1 {f}) (2 {g}))", lambda x, fm=fm, gm=gm: (fm(x), gm(x)))
        if kind == "cases":
            (f, fm), (t, tm) = self.arrow("U", tgt, depth - 1), self.arrow("U", tgt, depth - 1)
            return (f"(cases (false {f}) (true {t}))", lambda x, fm=fm, tm=tm: tm(()) if x else fm(()))
        mid = rng.choice(["B", "P"] if depth > 0 else ["B"])
        (f, fm), (g, gm) = self.arrow(src, mid, depth - 1), self.arrow(mid, tgt, depth - 1)
        return (f"(seq (to {TY[mid]} {f}) {g})", lambda x, fm=fm, gm=gm: gm(fm(x)))

    def variant(self, src, tgt, f):
        """A second side: an equal one by a law (about half the time), or another random arrow."""
        text, m = f
        rng = self.rng
        k = rng.randrange(6)
        if k == 0:
            return (f"(seq {text} id)", m)
        if k == 1 and tgt == "B":
            return (f"(seq {text} not not)", m)
        if k == 2 and tgt == "B":
            return (f"(seq (tupling (1 {text}) (2 (tupling))) .1)", m)
        if k == 3 and src == "B":
            return (f"(seq (cases (false ff) (true tt)) {text})", m)
        return self.arrow(src, tgt, 2)


def equal(src, l, r, values=None):
    return all(l(v) == r(v) for v in (values or VALUES[src]))


class Stmts:
    """The statements of one file: its text, and for each statement its form and what is known."""

    def __init__(self, tag):
        self.tag, self.lines, self.meta, self.n = tag, [], {}, 0

    def name(self, kind):
        self.n += 1
        return f"{kind}{self.n}"

    def add(self, form, decl_name, text, known_false, canary=False):
        self.lines.append(text)
        self.meta[decl_name] = (form, known_false, canary)


def theorem(st, form, sk, ends, l, r, false, prefix="t"):
    n = st.name(prefix)
    st.add(form, f"{sk}.{n}" if sk else n, f"(theorem {n} {ends} (= {l} {r}))", false)


def canary(st, sk, ends="(-> (record) B)", l="true.", r="false."):
    n = st.name("C-canary")
    st.add("canary", f"{sk}.{n}" if sk else n, f"(theorem {n} {ends} (= {l} {r}))", True, canary=True)


def form_records(g, st, k):
    for _ in range(k):
        src, tgt = g.rng.choice([("B", "B"), ("P", "B"), ("B", "P"), ("P", "P")])
        f = g.arrow(src, tgt)
        h = g.variant(src, tgt, f)
        theorem(st, "records", "", f"(-> {TY[src]} {TY[tgt]})", f[0], h[0], not equal(src, f[1], h[1]))
    canary(st, "")


def form_context(g, st, k):
    # A definition in the context B, from B: a case on the input whose legs read the context.
    legs = [("ask", lambda e: e), ("(seq ask not)", lambda e: not e), ("tt", lambda e: True), ("ff", lambda e: False)]
    for _ in range(k):
        (fl, fm), (tl, tm) = g.rng.choice(legs), g.rng.choice(legs)
        d = st.name("ctx")
        st.lines.append(f"(def {d} (in B) (-> B B) (cases (false {fl}) (true {tl})))")
        meaning = lambda p, fm=fm, tm=tm: tm(p[0]) if p[1] else fm(p[0])
        h = g.arrow("P", "B")
        theorem(st, "context", "", "(-> (tuple B B) B)", f"(run {d})", h[0], not equal("P", meaning, h[1]))
        # the same at a reindexing along not
        theorem(st, "context", "", "(-> (tuple B B) B)", f"(run (sub not {d}))",
                f"(seq (tupling (1 (seq .1 not)) (2 .2)) (run {d}))", False)
    canary(st, "")


def form_exp(g, st, k):
    for _ in range(k):
        f, x = g.arrow("P", "B"), g.arrow("B", "B")
        lhs = f"(seq (tupling (1 (curry (from (tuple B B) {f[0]}))) (2 {x[0]})) ev)"
        h = g.variant("B", "B", (f"(seq (tupling (1 id) (2 {x[0]})) {f[0]})", lambda b, f=f, x=x: f[1]((b, x[1](b)))))
        mean = lambda b, f=f, x=x: f[1]((b, x[1](b)))
        theorem(st, "exponentials", "", "(-> B B)", lhs, h[0], not equal("B", mean, h[1]))
        f2 = g.variant("P", "B", f)
        theorem(st, "exponentials", "", "(-> B (=> B B))", f"(curry (from (tuple B B) {f[0]}))", f"(curry (from (tuple B B) {f2[0]}))",
                not equal("P", f[1], f2[1]))
    canary(st, "")


def fold_n(z, s):
    """The fold of the naturals into B with legs z, s: its value at n."""
    def m(n):
        v = z
        for _ in range(n):
            v = s(v)
        return v
    return m


def form_naturals(g, st, k):
    ups = [("not", lambda b: not b), ("id", lambda b: b), ("(seq (tupling) tt)", lambda b: True)]
    for _ in range(k):
        (z, zm), (s, sm) = g.rng.choice([("tt", True), ("ff", False)]), g.rng.choice(ups)
        (z2, zm2), (s2, sm2) = g.rng.choice([("tt", True), ("ff", False)]), g.rng.choice(ups)
        lhs, lm = f"(fold N (cases (zero {z}) (succ {s})))", fold_n(zm, sm)
        if g.rng.random() < 0.5:
            rhs, rm = f"(seq succ succ (fold N (cases (zero {z}) (succ {s}))))", lambda n, lm=lm: lm(n + 2)
        else:
            rhs, rm = f"(fold N (cases (zero {z2}) (succ {s2})))", fold_n(zm2, sm2)
        theorem(st, "naturals", "", "(-> N B)", lhs, rhs, not equal("N", lm, rm, range(8)))
    canary(st, "")


def lists_upto(n):
    out = [()]
    for _ in range(n):
        out = out + [(b,) + l for l in out for b in (False, True) if len(l) < n]
    return list(set(out))


def form_lists(g, st, k):
    for _ in range(k):
        (z, zm) = g.rng.choice([("tt", True), ("ff", False)])
        steps = [("(seq .tail not)", lambda h, t: not t), ("(seq (tupling (1 .head) (2 .tail)) xor)", lambda h, t: h != t),
                 ("(seq (tupling (1 .head) (2 .tail)) and)", lambda h, t: h and t), (".tail", lambda h, t: t)]
        (c, cm) = g.rng.choice(steps)
        def fold(l, zm=zm, cm=cm):
            v = zm
            for h in reversed(l):
                v = cm(h, v)
            return v
        f = f"(fold List (cases (nil {z}) (cons {c})))"
        (m, mm) = g.rng.choice([("not", lambda b: not b), ("id", lambda b: b)])
        (c2, cm2) = g.rng.choice(steps)
        def fold2(l, zm=zm, cm2=cm2, mm=mm):
            v = zm
            for h in reversed(l):
                v = cm2(mm(h), v)
            return v
        rhs = f"(seq (map List {m}) (fold List (cases (nil {z}) (cons {c2}))))"
        theorem(st, "lists", "", "(-> (List B) B)", f, rhs, not equal("L", fold, fold2, lists_upto(4)))
    canary(st, "")


def form_diagrams(g, st, k):
    for _ in range(k):
        sk = "D" + st.name("s")
        (f, fm), (h, hm) = g.arrow("B", "B", 1), g.arrow("B", "B", 1)
        eq = [x for x in (False, True) if fm(x) == hm(x)]
        st.lines.append(f"(sketch {sk})")
        st.lines.append(f"(host {sk})")
        st.lines.append(f"(over {sk}")
        st.lines.append(f"  (dia Eq (vertex a B) (vertex b B) (edge a b {f}) (edge a b {h}))")
        # out of the equaliser, compared on the values at which the two edges agree
        (u, um), (v, vm) = g.arrow("B", "B", 1), g.arrow("B", "B", 1)
        theorem(st, "diagrams", sk, "(-> (lim Eq) B)", f"(seq (leg Eq a) {u})", f"(seq (leg Eq a) {v})",
                any(um(x) != vm(x) for x in eq))
        theorem(st, "diagrams", sk, "(-> (lim Eq) B)", f"(seq (leg Eq a) {f})", f"(leg Eq b)", False)
        # a cone that owes its second edge at the leg w
        (w, wm) = g.arrow("B", "B", 1)
        owes_true = all(fm(wm(x)) == hm(wm(x)) for x in (False, True))
        d = st.name("m")
        st.lines.append(f"  (def {d} (-> B (lim Eq)) (mediate (cone Eq (a {w}))))")
        st.meta[f"{sk}.{d}"] = ("diagrams", not owes_true, False)
        (y, ym) = g.arrow("B", "B", 1)
        # through a cone that owes a false equation it must not be run, let alone proved
        theorem(st, "diagrams", sk, "(-> B B)", f"(seq {d} (leg Eq a))", y, not equal("B", wm, ym) or not owes_true)
        # a colimit: the cocone of two legs owing the edge
        st.lines.append(f"  (dia Q (vertex a B) (vertex b B) (edge a b {f}))")
        (p, pm), (q, qm) = g.arrow("B", "B", 1), g.arrow("B", "B", 1)
        co_true = all(qm(fm(x)) == pm(x) for x in (False, True))
        e = st.name("e")
        st.lines.append(f"  (def {e} (-> (colim Q) B) (mediate (cocone Q (a {p}) (b {q}))))")
        st.meta[f"{sk}.{e}"] = ("diagrams", not co_true, False)
        (z, zm) = g.arrow("B", "B", 1)
        theorem(st, "diagrams", sk, "(-> B B)", f"(seq (coleg Q b) {e})", z, not equal("B", qm, zm) or not co_true)
        canary(st, sk)
        st.lines.append(")")


def form_models(g, st, k):
    # A sketch with an object and an arrow symbol, definitions over it, used at models in place and
    # declared, the caller's own object named like the source's.
    st.lines.append("(sketch F (ob X) (ar f (-> X X))")
    st.lines.append("  (def twice (-> X X) (seq f f))")
    st.lines.append("  (def once (a) (-> (tuple X a) (tuple X a)) (tupling (1 (seq .1 f)) (2 .2))))")
    st.lines.append("(sketch H (ob X))")
    st.lines.append("(host H (ob X Int))")
    st.lines.append("(over H")
    for _ in range(k):
        (i, im) = g.arrow("B", "B", 1)
        (e, em) = g.variant("B", "B", (f"(seq {i} {i})", lambda x, im=im: im(im(x))))
        theorem(st, "models", "H", "(-> B B)", f"(at ((X B) (f {i})) F.twice)", e,
                not equal("B", lambda x, im=im: im(im(x)), em))
        (h, hm) = g.variant("B", "B", (i, im))
        theorem(st, "models", "H", "(-> (tuple B X) (tuple B X))", f"(at ((X B) (f {i})) F.once)",
                f"(tupling (1 (seq .1 {h})) (2 .2))", not equal("B", im, hm))
    canary(st, "H")
    st.lines.append(")")
    imgs = [g.arrow("B", "B", 1) for _ in range(2)]
    for j, (i, im) in enumerate(imgs):
        st.lines.append(f"(model M{j} (-> F H) (ob X B) (ar f {i}))")
    st.lines.append("(over H")
    for j, (i, im) in enumerate(imgs):
        (e, em) = g.arrow("B", "B", 2)
        theorem(st, "models", "H", "(-> B B)", f"(at M{j} twice)", e, not equal("B", lambda x, im=im: im(im(x)), em))
    st.lines.append(")")


def form_laws(g, st, k):
    # A sketch with a law and no host: what is proved over it holds at every model of the law. The
    # generator holds two models with X the booleans (k the identity, and k constantly true).
    models = [lambda x: x, lambda x: True]
    st.lines.append("(sketch L (ob X) (ar k (-> X X)) (law kk (-> X X) (= (seq k k) k))")
    for _ in range(k):
        i, j = g.rng.randrange(4), g.rng.randrange(4)
        w = lambda n: "id" if n == 0 else "(seq " + " ".join(["k"] * n) + ")" if n > 1 else "k"
        def power(m, n):
            def r(x):
                for _ in range(n):
                    x = m(x)
                return x
            return r
        false = any(not equal("B", power(m, i), power(m, j)) for m in models)
        theorem(st, "laws", "L", "(-> X X)", w(i), w(j), false)
    canary(st, "L", "(-> X B)", "(seq (tupling) true.)", "(seq (tupling) false.)")
    st.lines.append(")")


def form_admission(g, st, k):
    for _ in range(k):
        f = g.arrow("B", "B")
        h = g.variant("B", "B", f)
        false = not equal("B", f[1], h[1])
        n = st.name("adm")
        st.lines.append(f"(theorem {n} (-> B B) (= {f[0]} {h[0]}))")
        st.lines.append(f"(admit {n})")
        st.meta[n] = ("admission", False, False)  # admitted: its line says so
        # a consequence, proved only with it when it is false
        theorem(st, "admission", "", "(-> B B)", f"(seq {f[0]} not)", f"(seq {h[0]} not)", false)
    canary(st, "")


def form_capture(g, st, k):
    # A law-dependent definition, home-only, beside polymorphic definitions used in place at the
    # caller's objects (the form inplace-instance-owner): the constants after
    # the round trip through Option are compared, so each statement is as true as they are equal.
    st.lines.append("(data Option (a) (variant (none (record)) (some a)))")
    st.lines.append("(dia E (vertex a (record)) (vertex b B) (edge a b true.) (edge a b false.))")
    st.lines.append("(sketch Witness (ar pt (-> B (lim E)))")
    st.lines.append("  (theorem empty-elim (-> (record) B) (= true. (seq true. pt (leg E b)) false.)))")
    st.meta["Witness.empty-elim"] = ("capture", False, False)
    st.lines.append("(sketch F (ob X) (def nil (a) (-> (record) (Option a)) none) (def forget (a) (-> (Option a) (record)) (tupling)))")
    st.lines.append("(sketch Evil (ob X)")
    st.lines.append("  (law empty (-> X B) (= (seq (tupling) true.) (seq (tupling) false.)))")
    st.lines.append("  (def w (-> X (lim E)) (mediate (cone E (a (tupling)))))")
    st.lines.append("  (dia D (vertex a X) (vertex b B) (edge a b (seq w (leg E b))))")
    consts = [("tt", True), ("ff", False)]
    for _ in range(k):
        (c, cm), (d, dm) = g.rng.choice(consts), g.rng.choice(consts)
        theorem(st, "capture", "Evil", "(-> (record) B)",
                f"(seq (to (Option (lim D)) (at ((X B)) F.nil)) (at ((X B)) F.forget) {c})", d, cm != dm)
    canary(st, "Evil")
    st.lines.append(")")


FORMS = [("records", form_records, 6), ("context", form_context, 3), ("exponentials", form_exp, 3),
         ("naturals", form_naturals, 4), ("lists", form_lists, 4), ("diagrams", form_diagrams, 2),
         ("models", form_models, 3), ("laws", form_laws, 5), ("admission", form_admission, 3),
         ("capture", form_capture, 3)]

VERDICT = re.compile(r"^([^ :]+): (.*)$")


def classify(v):
    if v.startswith("proved"):
        return "proved"
    if v.startswith("refuted") or v.startswith("not admitted (") and "refuted by a sample" in v:
        return "refuted"
    if v.startswith("admitted (owes"):
        return "proved"
    return "neither"


def run(bin_, path, extra, args):
    t0 = time.time()
    r = run1(bin_, path, extra, args)
    return r + (time.time() - t0,)


def run1(bin_, path, extra, args):
    limits = [] if args.no_limits else ["--time", str(args.time), "--memory", str(args.memory)]
    cmd = [bin_, "prove"] + limits + extra + [path]
    try:
        p = subprocess.run(cmd, capture_output=True, text=True, timeout=args.file_timeout)
        # a run that did not end well checked nothing, whatever it printed
        out = p.stdout + p.stderr if p.returncode == 0 else ""
    except subprocess.TimeoutExpired:
        out = ""
    return {m.group(1): m.group(2) for m in map(VERDICT.match, out.splitlines()) if m}, out


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--seed", type=int, default=20261119)
    ap.add_argument("--files", type=int, default=40, help="files of each form")
    ap.add_argument("--jobs", type=int, default=16)
    ap.add_argument("--time", type=int, default=3, help="seconds of one egglog run (a test of what follows with statements not proved is held to it too)")
    ap.add_argument("--memory", type=int, default=2000000, help="kB of one egglog run")
    ap.add_argument("--file-timeout", type=int, default=300)
    ap.add_argument("--no-limits", action="store_true", help="for a binary without --time and --memory")
    ap.add_argument("--keep", help="leave the generated files and outputs here")
    ap.add_argument("--bin", default=os.path.join(ROOT, ".lake/build/bin/lawvere"))
    args = ap.parse_args()
    bin_ = args.bin
    work = args.keep or tempfile.mkdtemp(prefix="lawvere-diff.")
    os.makedirs(work, exist_ok=True)
    rng = random.Random(args.seed)
    files = []
    for form, fn, k in FORMS:
        for i in range(args.files):
            st = Stmts(f"{form}{i}")
            fn(Gen(rng), st, k)
            path = os.path.join(work, f"{form}{i}.lw")
            with open(path, "w") as h:
                h.write(HEADER + "\n".join(st.lines) + "\n")
            files.append((form, path, st))
    start = time.time()
    jobs = [(p, extra) for _, p, _ in files for extra in ((), ("--no-samples",))]
    with ThreadPoolExecutor(args.jobs) as ex:
        results = dict(zip(jobs, ex.map(lambda j: run(bin_, j[0], list(j[1]), args), jobs)))
    status = 0
    counts = {}
    unchecked = 0
    slowest = (0, "")
    for form, path, st in files:
        (ws, wout, wt), (ns, nout, nt) = results[(path, ())], results[(path, ("--no-samples",))]
        slowest = max(slowest, (wt, path), (nt, path))
        if args.keep:
            open(path + ".prove", "w").write(wout)
            open(path + ".no-samples", "w").write(nout)
        # both runs must have given a line for every statement: one that did not checked nothing
        if not all(n in ws and n in ns for n in st.meta):
            unchecked += 1
            print(f"not checked: {path}: {(wout or nout).strip()[:300]}")
            continue
        for name, (f, known_false, is_canary) in st.meta.items():
            c = counts.setdefault(f, {"statements": 0, "known false": 0, "of them not refuted": 0, "refuted": 0, "proved": 0, "neither": 0,
                                      "true proved": 0})
            c["statements"] += 1
            c["known false"] += known_false
            w, n = ws.get(name, ""), ns.get(name, "")
            cw, cn = classify(w), classify(n)
            c["of them not refuted"] += known_false and cw != "refuted"
            c["true proved"] += not known_false and cn == "proved"
            c[cw if cw == "refuted" else cn] += 1
            admitted_help = "; with the admitted" in n
            # a generated statement always has a verdict: no verdict is a fault of the emitter
            if n.startswith("no verdict") or w.startswith("no verdict"):
                print(f"FAIL  {path}: {name} has no verdict: {n if n.startswith('no verdict') else w}")
                status = 1
            if cn == "proved" and not admitted_help and (known_false or cw == "refuted"):
                print(f"FAIL  {path}: {name} is {'a canary' if is_canary else 'false'} and proved without samples: {n}")
                status = 1
            if cw == "proved" and known_false and "; with the admitted" not in w:
                print(f"FAIL  {path}: {name} is false and proved with samples: {w}")
                status = 1
    total = sum(c["statements"] for c in counts.values())
    # A run that proves too few of the statements known true checked nothing (no egglog, a silent
    # mode): most of them are proved today.
    for f, c in counts.items():
        known_true = c["statements"] - c["known false"]
        if known_true >= 8 and c["true proved"] < known_true // 4:
            print(f"FAIL  {f}: only {c['true proved']} of {known_true} statements not known false were proved without samples")
            status = 1
    print(f"differential check, seed {args.seed}: {total} statements in {len(files) - unchecked} files "
          f"({unchecked} not checked), {time.time() - start:.0f} s, the slowest run {slowest[0]:.0f} s ({os.path.basename(slowest[1])})")
    for f, c in counts.items():
        print(f"  {f:13} " + ", ".join(f"{k} {v}" for k, v in c.items()))
    if unchecked:
        status = 1
    sys.exit(status)


if __name__ == "__main__":
    main()
