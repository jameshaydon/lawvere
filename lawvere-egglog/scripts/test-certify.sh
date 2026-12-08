#!/usr/bin/env bash
# scripts/test-certify.sh: certificates that Lean must accept, and the controls it must reject.
#
# - parity.lw and filter.lw certified: isOdd's debt, isOdd-computes and the rest of the parity
#   development, filter-and, and-comm and filter-comm accepted by Lean, on standard axioms only.
# - parity with the succ scope of isOdd's debt dropped: the debt is rejected, and so is every
#   certificate that uses isOdd.
# - parity with plusTwo one successor, given the derivations of the true one: rejected.
# - a false proof, Evil.C-capture, from a theory that equates arrows of different sources (pinned
#   under examples/lang/certify/capture): rejected, at w used at the Booleans.
# - the boundary cases (examples/lang/certify/boundary.lw): a definition and a theorem of one
#   name, a sketch symbol spelt like a constant of the library, a theorem stated before a law:
#   each certified as its own statement, the symbol not the constant, without the later law; a
#   symbol whose encoded name holds the text of a hypothesis's name rests on no admission.
# - each step of the derivations of isOdd-computes and filter-comm's cons scope altered, its rule
#   renamed or two arrows of its substitution exchanged (scripts/certify-mutants.py): rejected.
# - more families, their steps altered the same way: an induction on a component (append-assoc's
#   cons scope), split (split-leg-a), a statement under an admission (after-wash), the nested
#   fold, arrows at a stage, map fusion and extensionality (build-flatten's first step);
#   append-assoc without its nil scope rejected; after-wash's certificate names the admission it
#   rests on.
# - false proofs from unsound theories (pinned under examples/lang/certify/replay):
#   rule-head-untyped (a statement true at the unit used at A × A: rejected by Lean; one at an
#   object variable it does not bind: no certificate); model-witness (a theorem of a sketch with
#   no model used outside it: no certificate; a law of one sketch used outside it: rejected by
#   Lean); their true neighbours accepted.
# - names that could be confused (examples/lang/certify/names), each false statement given
#   another's derivation: a free data type named like one of the file (rejected: it has no
#   reading), an arrow symbol named like a constructor (refused); a debt and a theorem of one
#   name kept apart by the gate; a constructor of a data type not read named like an arrow symbol
#   (refused); two admitted statements printed alike (refused by the gate); a sibling's arrow
#   named like a parent's object (refused by the checker).
#
# egglog is found through LAWVERE_EGGLOG, or at .tools/egglog/bin/egglog. Build first: lake build.
# The run needs a time and a memory limit from outside: Lean checks large files here.
set -u
root="$(cd "$(dirname "$0")/.." && pwd)"
cd "$root" || exit 2
export LAWVERE_EGGLOG="${LAWVERE_EGGLOG:-$root/.tools/egglog/bin/egglog}"
bin="$root/.lake/build/bin/lawvere"
[ -x "$bin" ] || { echo "no $bin: run lake build first"; exit 2; }
[ -x "$LAWVERE_EGGLOG" ] || { echo "no egglog at $LAWVERE_EGGLOG: set LAWVERE_EGGLOG"; exit 2; }
work="$(mktemp -d "${TMPDIR:-/tmp}/lawvere-certify.XXXXXX")"
trap 'rm -rf "$work"' EXIT
status=0
expect() { # FILE NAME PATTERN: the line of the certificate NAME matches PATTERN
  local line
  line=$(grep -F "$2: " "$1" | head -1)
  if printf '%s\n' "$line" | grep -qE "$3"; then echo "ok    $2: $3"
  else echo "FAIL  $2: expected /$3/, got: ${line:0:300}"; status=1; fi
}
std='(propext|Quot\.sound|Classical\.choice)'
accepted="accepted by Lean \\(.* (depends on axioms: \\[$std(, $std)*\\]|does not depend on any axioms)\\)"

# a certify run, its lines in $work/NAME.txt; a mutant sweep, in $work/NAME.txt
cert() { local n="$1"; shift; timeout 1800 "$bin" certify --no-samples "$@" > "$work/$n.txt" 2>&1; }
mut() { local n="$1"; shift; python3 scripts/certify-mutants.py "$bin" "$@" > "$work/$n.txt" 2>&1 || touch "$work/$n.fail"; }

# the certifications, at once
cert parity --keep "$work/parity" examples/lang/parity.lw &
cert filter --keep "$work/filter" examples/lang/filter.lw &
cert boundary --keep "$work/boundary" examples/lang/certify/boundary.lw &
cert append --keep "$work/append" examples/lang/append.lw &
cert edges --keep "$work/edges" examples/lang/edges.lw &
cert regress --keep "$work/regress" examples/lang/edges-regress.lw &
cert gibbons --keep "$work/gibbons" examples/lang/gibbons.lw &
# the false proofs, from their pinned theories
mkdir "$work/capture" && cp examples/lang/certify/capture/*.egg "$work/capture/"
cert capture --reuse --keep "$work/capture" examples/lang/certify/captured-witness.lw &
# names that could be confused: a derivation of another statement put in place of a false one's
for r in clash:S_46_bogus symbol:S_46_distinct; do
  f="${r%%:*}"; mkdir "$work/$f" && cp "examples/lang/certify/names/$f.${r##*:}.proof" "$work/$f/${r##*:}.proof"
  cert "$f" --reuse --keep "$work/$f" "examples/lang/certify/names/$f.lw" &
done
cert owners --keep "$work/owners" examples/lang/certify/names/owners.lw &
cert multisort --keep "$work/multisort" examples/lang/certify/names/multisort.lw &
cert labels --keep "$work/labels" examples/lang/certify/names/admission-labels.lw &
cert sibling --keep "$work/sibling" examples/lang/certify/names/sibling-arrows.lw &
for h in rule-head-untyped model-witness; do
  mkdir "$work/$h" && cp examples/lang/certify/replay/$h/*.egg "$work/$h/"
  cert "$h" --reuse --keep "$work/$h" "examples/lang/certify/replay/$h.lw" &
done
wait

for n in l_owed_isOdd_n1 l_thm_isOdd_hcomputes l_thm_glue l_owed_flip_n1 l_thm_isOdd_hflip l_thm_flip_hflip; do
  expect "$work/parity.txt" "$n" "$accepted"
done
for n in l_thm_Preds_sfilter_hand l_thm_and_hcomm l_thm_Preds_sfilter_hcomm; do
  expect "$work/filter.txt" "$n" "$accepted"
done
expect "$work/capture.txt" l_thm_Witness_sempty_helim "$accepted"
expect "$work/capture.txt" l_owed_Evil_sw_n1 "$accepted"
expect "$work/capture.txt" l_thm_Evil_sC_hcapture 'rejected by Lean: .*l_def_Evil_sw Bool l_law_empty'
expect "$work/boundary.txt" l_thm_S_sreflexive "$accepted"
expect "$work/boundary.txt" l_thm_Bits_sid_hafter_htrue "$accepted"
expect "$work/boundary.txt" l_thm_P_sid_hafter_hf "$accepted"
grep -q 'theorem l_thm_Bits_sid_hafter_htrue (l_ar_Tru : Unit → Bool) :$' "$work/boundary/boundary.lean" \
  && grep -A1 'theorem l_thm_Bits_sid_hafter_htrue' "$work/boundary/boundary.lean" | grep -qF '((Comp Tru (Idn Bool)) : Unit → Bool) = Tru' \
  && echo "ok    the constant true., not the symbol Tru" || { echo "FAIL  Bits.id-after-true reads the symbol"; status=1; }
grep -A1 'theorem l_thm_P_sid_hafter_hf' "$work/boundary/boundary.lean" | grep -q 'l_law' \
  && { echo "FAIL  P.id-after-f has the later law as a hypothesis"; status=1; } || echo "ok    P.id-after-f without the later law"
expect "$work/boundary.txt" l_thm_Cells_sright_hid 'accepted by Lean \([^)]*\); '
expect "$work/rule-head-untyped.txt" l_thm_swap_hunit "$accepted"
expect "$work/rule-head-untyped.txt" l_thm_S2_sC_hswap_hunit_hat_hA 'rejected by Lean: Application type mismatch'
expect "$work/rule-head-untyped.txt" l_thm_S2_sC_hswap_hunit_hat_hfg 'rejected by Lean: Application type mismatch'
expect "$work/rule-head-untyped.txt" l_thm_S2_sC_heta_hunit_hat_hf 'no certificate; not translated: the rule eta-unit at no x-X'
expect "$work/model-witness.txt" l_thm_Local_scollapse "$accepted"
expect "$work/model-witness.txt" l_thm_C_hmissing_hmodel_hwitness 'no certificate; not translated: the rule Local.collapse at no s-witness'
expect "$work/model-witness.txt" l_thm_C_hforeign_hsketch_hlaw 'rejected by Lean: Unknown identifier `l_law_inconsistent`'
expect "$work/clash.txt" l_thm_S_sbogus 'rejected by Lean: Unknown identifier'
expect "$work/symbol.txt" l_thm_S_sdistinct 'not read: T.zero is both an arrow symbol and a constructor here'
expect "$work/owners.txt" l_owed_same_n1 "$accepted"
grep -q '^statement debt same: certified$' "$work/owners.txt" && ! grep -q '^proved but not certified' "$work/owners.txt" \
  && echo "ok    a debt and a theorem of one name apart" || { echo "FAIL  the debt same and the theorem same"; status=1; }
grep -q 'S.selected: not read: D.b is both an arrow symbol and a constructor here' "$work/multisort.txt" \
  && echo "ok    a constructor of a data type not read is not an arrow symbol" || { echo "FAIL  multisort"; status=1; }
grep -q '^statement theorem A.use-f: certified, under the admitted A.B.fact (a name two admitted statements share)$' "$work/labels.txt" \
  && grep -q '^proved but not certified, or certified under an admission its line does not name: .*l_thm_A_suse_hf' "$work/labels.txt" \
  && echo "ok    an admission's shared name refused by the gate" || { echo "FAIL  admission-labels"; status=1; }
grep -q 'pick, a symbol of Left, is not listed and Right does not have it from Left' "$work/sibling.txt" \
  && echo "ok    a sibling's arrow is not inherited through an object of its name" || { echo "FAIL  sibling-arrows"; status=1; }
expect "$work/append.txt" l_thm_append_hassoc "$accepted"
expect "$work/regress.txt" l_thm_after_hwash "$accepted, under the admitted believe;"
expect "$work/gibbons.txt" l_step_Fields_sbuild_hflatten_n1 "$accepted"

# what must fail: a scope dropped, a definition changed under the derivations of the true one
mkdir "$work/nosucc" && cp "$work"/parity/*.egg "$work"/parity/*.proof "$work/nosucc/" && rm "$work"/nosucc/isOdd.owed1.ind1.succ.*
cert nosucc --reuse --keep "$work/nosucc" examples/lang/parity.lw &
sed 's/(def plusTwo (-> Nat Nat) (seq succ succ))/(def plusTwo (-> Nat Nat) succ)/' examples/lang/parity.lw > "$work/parity-one.lw"
mkdir "$work/one" && cp "$work"/parity/*.egg "$work"/parity/*.proof "$work/one/"
cert one --reuse --keep "$work/one" "$work/parity-one.lw" &
mkdir "$work/nonil" && cp "$work"/append/*.egg "$work"/append/*.proof "$work/nonil/" && rm "$work"/nonil/append-assoc.ind1.nil.*
cert nonil --reuse --keep "$work/nonil" examples/lang/append.lw &
wait
expect "$work/nosucc.txt" l_owed_isOdd_n1 'rejected by Lean: unsolved goals case l_case_succ'
expect "$work/nosucc.txt" l_thm_isOdd_hcomputes 'rejected'
expect "$work/one.txt" l_owed_isOdd_n1 'rejected by Lean'
expect "$work/one.txt" l_thm_isOdd_hcomputes 'rejected'
expect "$work/nonil.txt" l_thm_append_hassoc 'rejected by Lean: unsolved goals case l_case_nil'

# the mutant sweeps, at once
mut mut1 examples/lang/parity.lw "$work/parity" isOdd-computes l_thm_isOdd_hcomputes &
mut mut2 examples/lang/filter.lw "$work/filter" Preds_46_filter-comm.ind1.cons l_thm_Preds_sfilter_hcomm --limit 40 &
mut mut3 examples/lang/append.lw "$work/append" append-assoc.ind1.cons l_thm_append_hassoc --limit 20 &
mut mut4 examples/lang/edges.lw "$work/edges" split-leg-a l_thm_split_hleg_ha --only 'split|lim-ext|med-leg' &
mut mut5 examples/lang/edges-regress.lw "$work/regress" after-wash.admitted l_thm_after_hwash &
mut mut6 examples/lang/gibbons.lw "$work/gibbons" Fields_46_build-flatten.step1.ind1.cons l_step_Fields_sbuild_hflatten_n1 \
  --only 'flatten-node|arg-ext|Map.List-comp|IH|mktree-cons' --limit 8 &
wait
for k in 1 2 3 4 5 6; do tail -1 "$work/mut$k.txt"; [ -e "$work/mut$k.fail" ] && status=1; done
grep '^accepted:' "$work"/mut*.txt && status=1
exit $status
