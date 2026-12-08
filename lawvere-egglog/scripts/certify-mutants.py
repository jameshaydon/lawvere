#!/usr/bin/env python3
"""certify-mutants.py: alter one step of egglog's derivation at a time and check that the
certificate is rejected.

    certify-mutants.py LAWVERE_BIN SOURCE.lw KEPT_DIR TAG CERT [--limit N] [--only REGEX]

KEPT_DIR is the directory of a `lawvere certify --keep` run of SOURCE.lw; TAG.proof there is the
derivation to alter (egglog's --proofs output); CERT is the Lean name of the certificate it is a
step of, as certify prints it. For each step by a named rule whose conclusion is not a
reflexivity, two mutants: the rule's name replaced by another (a rule of the prelude by the
next one; any other by a sibling of its family: fusion and identity of an action, the two
directions of a hypothesis or a theorem, the computations after two constructors, the two
parts of a split, extensionality of a limit and its goal form; not two legs of a cone, which
may be one by definition), and two arrows of its
substitution exchanged (or its only one replaced by an identity). --only REGEX alters only the
steps whose rule name matches. Each mutant is
checked by `lawvere certify --reuse` in a copy of KEPT_DIR. A mutant whose Lean file is the same
as the unaltered one altered a step the certificate does not use (a typing premise, which is
never read) and is not counted. Prints one line per mutant and a summary; exits 1 when a mutant
that changed the certificate was accepted.
"""
import os
import re
import shutil
import subprocess
import sys
import tempfile

RULES = ["comp", "id", "ev", "fst", "snd", "pair-fusion", "caseBC", "ext", "case", "legs",
         "caseBool-true", "caseBool-false", "ite-true", "ite-false", "ite-fusion", "unit"]


def parse(text):
    toks = re.findall(r'\(|\)|"(?:[^"\\]|\\.)*"|[^\s()]+', text)
    stack, out = [], []
    for t in toks:
        if t == '(':
            stack.append([])
        elif t == ')':
            x = stack.pop()
            (stack[-1] if stack else out).append(x)
        else:
            (stack[-1] if stack else out).append(t)
    return out


def show(x):
    return x if isinstance(x, str) else "(" + " ".join(show(y) for y in x) + ")"


def rules(forms):
    """Every Rule node, with a path to it."""
    found = []

    def walk(x):
        if isinstance(x, list):
            if x and x[0] == "Rule" and len(x) >= 3 and isinstance(x[1], list) and x[1][:1] == ["="]:
                found.append(x)
            for y in x:
                walk(y)
    for f in forms:
        walk(f)
    return found


def sibling(old):
    """Another rule of the same family, or None."""
    # (the legs of a cone or cocone at two vertices are swapped only for a split's two parts: a
    # leg the checker fills in along an edge may be the other one by definition, which makes the
    # renamed step the same equation)
    swaps = [("-comp", "-id"), ("-l", "-r"), ("-cons", "-nil"), ("-lim-ext", "-legs"), ("-succ", "-zero")]
    if old.startswith("split-"):
        swaps.append(("-0", "-1"))
    for a, b in swaps:
        if old.endswith(a):
            return old[: -len(a)] + b
        if old.endswith(b):
            return old[: -len(b)] + a
    if old.endswith("-rev"):
        return old[: -len("-rev")]
    if "." in old and not old.startswith(("D.", "Fold.", "Map.", "UFold.", "run-", "def-", "wk-")):
        return old + "-rev"
    return None


def name_of(r):
    for y in r[2:]:
        if isinstance(y, list) and y[:1] == ["name"]:
            return y
    return None


def subst_of(r, lets):
    for y in r[2:]:
        z = lets.get(y, y) if isinstance(y, str) else y
        if isinstance(z, list) and z[:1] == ["substitution"]:
            return y, z
    return None, None


def main():
    args = sys.argv[1:]
    limit = 1000
    only = None
    if "--limit" in args:
        i = args.index("--limit")
        limit = int(args[i + 1])
        args = args[:i] + args[i + 2:]
    if "--only" in args:
        i = args.index("--only")
        only = re.compile(args[i + 1])
        args = args[:i] + args[i + 2:]
    lawvere, source, kept, tag, cert = args
    base = os.path.splitext(os.path.basename(source))[0]
    text = open(os.path.join(kept, tag + ".proof")).read()
    head, body = text[:text.index("(")], text[text.index("("):]

    def run(proof_text):
        d = tempfile.mkdtemp(dir=os.environ.get("TMPDIR"))
        try:
            for f in os.listdir(kept):
                if f.endswith(".proof") or f.endswith(".egg"):
                    shutil.copy(os.path.join(kept, f), d)
            open(os.path.join(d, tag + ".proof"), "w").write(proof_text)
            out = subprocess.run([lawvere, "certify", "--reuse", "--no-samples", "--keep", d, source],
                                 capture_output=True, text=True).stdout
            lean = open(os.path.join(d, base + ".lean")).read() if os.path.exists(os.path.join(d, base + ".lean")) else ""
            line = next((l for l in out.splitlines() if l.startswith(cert + ":")), "(no line)")
            return line, lean
        finally:
            shutil.rmtree(d)

    plain_line, plain_lean = run(text)
    if "accepted by Lean" not in plain_line:
        print("the unaltered derivation is not accepted:", plain_line)
        return 1
    mutants = 0
    rejected = 0
    dead = 0
    accepted = []
    n_rules = len(rules(parse(body)))
    for k in range(n_rules):
        for kind in ("name", "subst"):
            if mutants + dead >= limit:
                break
            forms = parse(body)
            lets = {f[1]: f[2] for f in forms if isinstance(f, list) and f[:1] == ["let"] and len(f) == 3}
            r = rules(forms)[k]
            concl = r[1]
            if show(concl[1]) == show(concl[2]):
                continue
            nm = name_of(r)
            if nm is None:
                continue
            old = nm[1].strip('"')
            if only and not only.search(old):
                continue
            new = RULES[(RULES.index(old) + 1) % len(RULES)] if old in RULES else sibling(old)
            if new is None and kind == "name":
                continue
            what = ""
            if kind == "name":
                nm[1] = '"' + new + '"'
                what = f"rule {old} -> {new}"
            else:
                import copy
                ref, sub = subst_of(r, lets)
                if sub is None:
                    continue
                # a copy, written into this step only: a shared substitution or entry stays as it is
                sub = copy.deepcopy(sub)
                entries = [copy.deepcopy(lets.get(e, e)) if isinstance(e, str) else e for e in sub[1:]]
                sub[1:] = entries
                arrows = [e for e in entries if isinstance(e, list) and len(e) == 2 and not e[0].startswith("@")]
                if len(arrows) >= 2 and show(arrows[0][1]) != show(arrows[1][1]):
                    a, b = arrows[0], arrows[1]
                    a[1], b[1] = b[1], a[1]
                    what = f"rule {old}: {a[0]} and {b[0]} exchanged"
                elif arrows:
                    arrows[0][1] = ["Id", ["One"]]
                    what = f"rule {old}: {arrows[0][0]} -> (Id (One))"
                else:
                    continue
                r[r.index(ref)] = sub
            line, lean = run(head + "\n".join(show(f) for f in forms) + "\n")
            if lean == plain_lean:
                dead += 1
                print(f"step {k}: {what}: not a step of the certificate")
                continue
            mutants += 1
            ok = "accepted by Lean" in line
            if ok:
                accepted.append(what)
            else:
                rejected += 1
            print(f"step {k}: {what}: {'ACCEPTED' if ok else 'rejected'}: {line[len(cert) + 2:][:160]}")
    print(f"{cert}: {mutants} mutants of its certificate, {rejected} rejected; {dead} altered no step it uses")
    for a in accepted:
        print("accepted:", a)
    return 0 if not accepted else 1


if __name__ == "__main__":
    sys.exit(main())
