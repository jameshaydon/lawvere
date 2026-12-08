"""scripts/certify-pins.py EXPECTED LISTED WORK: the certificates of the examples against the pins.

EXPECTED holds the pinned prover output of each example file (FILE.no-samples.txt); WORK holds
certify's output for each (FILE.txt) and how it ended (FILE.exit). A statement is pinned when its
line there says `proved (` or `admitted (owes`; it must be certified (certify's line
`statement NAME: certified`) or listed in LISTED, one line `FILE theorem|debt NAME: reason` each (blank lines
and lines starting with `#` aside). Statements are keyed by file and name: one name may be
pinned in several files, and by kind: a theorem and a debt may share a name. A data type's
generated declaration or lemma rejected by Lean fails the check too. Exit 1 on a pinned statement neither certified nor listed, a listed one
that is certified or not pinned, or a certify run that ended other than 0 or 1.
"""
import os
import re
import sys


def pinned(expected):
    out = {}
    for name in sorted(os.listdir(expected)):
        if not name.endswith(".no-samples.txt"):
            continue
        f = name[: -len(".no-samples.txt")]
        for line in open(os.path.join(expected, name)):
            m = re.match(r"^(\S+): (proved \(|admitted \(owes)", line)
            if m:
                kind = "debt" if m.group(2).startswith("admitted") else "theorem"
                key = (f, kind, m.group(1))
                if key in out:
                    sys.exit(f"{name}: {kind} {m.group(1)} pinned twice")
                allowed = line.split("; with the admitted ", 1)[1].strip().split(", ") if "; with the admitted " in line else []
                out[key] = allowed
    return out


def listed(path):
    out = {}
    for n, line in enumerate(open(path), 1):
        line = line.rstrip("\n")
        if not line.strip() or line.startswith("#"):
            continue
        m = re.match(r"^(\S+) (theorem|debt) (\S+): (.+)$", line)
        if not m:
            sys.exit(f"{path}:{n}: not `FILE theorem|debt NAME: reason`")
        key = (m.group(1), m.group(2), m.group(3))
        if key in out:
            sys.exit(f"{path}:{n}: listed twice")
        out[key] = m.group(4)
    return out


def certified(work, files):
    out, bad = {}, []
    for f in files:
        try:
            code = open(os.path.join(work, f + ".exit")).read().strip()
            text = open(os.path.join(work, f + ".txt")).read()
        except OSError:
            bad.append(f"{f}: no certify output")
            continue
        if code not in ("0", "1"):
            bad.append(f"{f}: certify ended {code}")
        # A data type's generated declaration or lemma that Lean rejects is a fault of the translator.
        # (A definition, or an admission of its cone, is rejected when what it owes is not
        # certified or it uses what is not read: by design, and its users fail with it.)
        for m in re.finditer(r"^(\S+): a declaration that is not a certificate, rejected by Lean", text, re.M):
            if not m.group(1).startswith(("l_def_", "l_adm_", "l_admT_", "l_admstmt_")):
                bad.append(f"{f}: {m.group(1)} rejected by Lean")
        for m in re.finditer(r"^statement (theorem|debt) (\S+): certified(?:, under the admitted (.+))?$", text, re.M):
            out[(f, m.group(1), m.group(2))] = m.group(3).split(", ") if m.group(3) else []
    return out, bad


def main():
    expected, listed_path, work = sys.argv[1:4]
    pins = pinned(expected)
    lists = listed(listed_path)
    files = sorted({k[0] for k in pins} | {os.path.basename(p)[:-3] for p in os.listdir(os.path.dirname(expected) or ".") if p.endswith(".lw")})
    certs, bad = certified(work, files)
    status = 0
    for b in bad:
        print("FAIL ", b)
        status = 1
    counts = {}
    for key, allowed in sorted(pins.items()):
        f, kind, name = key
        c = counts.setdefault(kind, [0, 0, 0, 0])
        c[0] += 1
        if key in certs:
            under = certs[key]
            # resting on an admission its pin does not name is a failure
            if any(a not in allowed for a in under):
                print(f"FAIL  {f} {kind} {name}: certified under {', '.join(under)}, its pin names {', '.join(allowed) or 'none'}")
                status = 1
                continue
            c[1] += 1
            if under:
                c[3] += 1
                print(f"under  {f} {kind} {name}: certified under the admitted {', '.join(under)}")
        elif key in lists:
            c[2] += 1
            print(f"listed {f} {kind} {name}: {lists[key]}")
        else:
            print(f"FAIL  {f} {kind} {name}: pinned, not certified and not listed")
            status = 1
    for key in sorted(lists):
        if key not in pins:
            print(f"FAIL  {' '.join(key)}: listed but not pinned")
            status = 1
        elif key in certs:
            print(f"FAIL  {' '.join(key)}: listed but certified")
            status = 1
    for kind, (n, ok, lst, und) in sorted(counts.items()):
        what = "proved lines" if kind == "theorem" else "debts admitted by proof"
        print(f"{what}: {n} pinned, {ok} certified ({und} of them under an admission), {lst} listed")
    sys.exit(status)


if __name__ == "__main__":
    main()
