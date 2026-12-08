import LawvereNext.Lang.Check

/-!
# Tests of the reader and the checker

Source texts with what the tool prints for them, pinned. The accepted programs are the files
under examples/lang/. Lean's `#guard_msgs`, `#guard` and `include_str` are used here only, to run the
checker and compare its output.
-/

namespace Lawvere.Lang.Tests

def run (src : String) : IO Unit := IO.println (report src)

/-- The ends of every sub-expression of the body of a definition. -/
def ends (src : String) (sketch defn : Name) : IO Unit :=
  match checkSource src with
  | .ok c =>
    match (c.sketches.find? (·.name == sketch)).bind (·.defs.find? (·.name == defn)) with
    | some d => IO.println d.body.showAllEnds
    | none => IO.println "no such definition"
  | .error e => IO.println e.show

/-- The S-expressions of a text, printed back. -/
def sexps (src : String) : IO Unit :=
  match readSExps src with
  | .ok xs => IO.println (" ".intercalate (xs.map SExp.show))
  | .error e => IO.println s!"{e.pos.show}: {e.msg}"

/-- List algebras with `Maybe`: five lines. -/
def lists : String := "(sketch ListAlg
  (ob elem list)
  (ar nil (-> (record) list))
  (ar cons (-> (record (head elem) (tail list)) list))
  (alias Maybe (variant (none (record)) (some elem))))
"

/-- The prelude and items over it. -/
def over (items : String) : IO Unit := run (lists ++ "(over ListAlg\n" ++ items ++ ")")

/-! ## Accepted

Each prints the checked sketch in canonical form: aliases expanded, rows in the canonical order
of their names, the ends of each law found. -/

/- Monoid with its three laws. The ends of the unit laws
are found; the legs of `unitR`, written `r` then `l`, are in canonical order. -/
/--
info: (sketch Monoid
  (ob carrier)
  (ar one (-> (record) carrier))
  (ar mul (-> (record (l carrier) (r carrier)) carrier))
  (law assoc (-> (record (x carrier) (y carrier) (z carrier)) carrier) (= (seq (tupling (l (seq (tupling (l .x) (r .y)) mul)) (r .z)) mul) (seq (tupling (l .x) (r (seq (tupling (l .y) (r .z)) mul))) mul)))
  (law unitL (-> carrier carrier) (= (seq (tupling (l (seq (tupling) one)) (r id)) mul) id))
  (law unitR (-> carrier carrier) (= (seq (tupling (l id) (r (seq (tupling) one))) mul) id)))
; not decided: the law assoc of Monoid is stated, not proved
; not decided: the law unitL of Monoid is stated, not proved
; not decided: the law unitR of Monoid is stated, not proved
-/
#guard_msgs in
#eval run (include_str "../../examples/lang/monoid.lw")

/- List algebras, with `Maybe` as an alias for a
variant, definitions into it by an injection and out of it by a case (`maybe`, `noneA`, `someA`,
`headCons`), a renaming of fields, one row in two written orders,
and a tuple as its numeral-labelled record. -/
/--
info: (sketch ListAlg
  (ob elem list)
  (alias Maybe (variant (none (record)) (some elem)))
  (ar nil (-> (record) list))
  (ar cons (-> (record (head elem) (tail list)) list))
  (def noneA (-> (record) (variant (none (record)) (some elem))) none.)
  (def someA (-> elem (variant (none (record)) (some elem))) some.)
  (def headCons (-> (record (head elem) (tail (variant (none (record)) (some elem)))) (variant (none (record)) (some elem))) (seq .head some.))
  (def single (-> elem list) (seq (tupling (head id) (tail (seq (tupling) nil))) cons))
  (def toList (-> (variant (none (record)) (some elem)) list) (cases (none nil) (some single)))
  (def viaMaybe (-> elem list) (seq some. (cases (none nil) (some single))))
  (def reorder (-> (record (head elem) (tail list)) (record (head elem) (tail list))) id)
  (def rename (-> (record (head elem) (tail list)) (record (first elem) (rest list))) (tupling (first .head) (rest .tail)))
  (def pair (-> (tuple elem list) (tuple elem list)) id)
  (def swap (-> (tuple elem list) (tuple list elem)) (tupling (1 .2) (2 .1))))
-/
#guard_msgs in
#eval run (include_str "../../examples/lang/lists.lw")

/- The two-sorted core syntax. -/
/--
info: (sketch Core
  (ob int bool expr test)
  (ar lit (-> (tuple int) expr))
  (ar zero (-> (record) expr))
  (ar add (-> (record (l expr) (r expr)) expr))
  (ar choose (-> (record (cond test) (no expr) (yes expr)) expr))
  (ar truth (-> (tuple bool) test))
  (ar le (-> (record (l expr) (r expr)) test))
  (ar both (-> (record (l test) (r test)) test)))
-/
#guard_msgs in
#eval run (include_str "../../examples/lang/core-syntax.lw")

/- A symbol typed into a variant, and a law whose injection finds its target from the other
side. -/
/--
info: (sketch Pred
  (ob nat)
  (ar zero (-> (record) nat))
  (ar succ (-> nat nat))
  (ar pred (-> nat (variant (none (record)) (some nat))))
  (law predSucc (-> nat (variant (none (record)) (some nat))) (= (seq succ pred) some.)))
; not decided: the law predSucc of Pred is stated, not proved
-/
#guard_msgs in
#eval run (include_str "../../examples/lang/pred.lw")

/- The checked body of a definition carries the ends of every sub-expression: here the variant
between the injection and the case, which the source does not write. -/
/--
info: (seq some. (cases (none nil) (some single))) : (-> elem list)
some. : (-> elem (variant (none (record)) (some elem)))
(cases (none nil) (some single)) : (-> (variant (none (record)) (some elem)) list)
nil : (-> (record) list)
single : (-> elem list)
-/
#guard_msgs in
#eval ends (include_str "../../examples/lang/lists.lw") "ListAlg" "viaMaybe"

/- An end that nothing determines is given by an annotation: compare `undetermined` below. -/
/--
info: (sketch ListAlg
  (ob elem list)
  (alias Maybe (variant (none (record)) (some elem)))
  (ar nil (-> (record) list))
  (ar cons (-> (record (head elem) (tail list)) list))
  (def toUnit (-> elem (record)) (seq some. (tupling))))
-/
#guard_msgs in
#eval over "  (def toUnit (-> elem (record)) (seq (to Maybe some.) (tupling)))"

/- The canonical form printed for a file is itself source text, and checks to itself. -/
#guard [include_str "../../examples/lang/monoid.lw", include_str "../../examples/lang/lists.lw",
  include_str "../../examples/lang/core-syntax.lw", include_str "../../examples/lang/pred.lw"].all
    fun src => report (report src) == report src

/-! ## Rejected

Each is the prelude `lists` and items over it, which begin on line 7. -/

/- A projection at a missing label. -/
/--
info: 7:55: error in definition bad of sketch ListAlg, at .hd:
  the source has no field hd
  source: (record (head elem) (tail list))
-/
#guard_msgs in
#eval over "  (def bad (-> (record (head elem) (tail list)) elem) .hd)"

/- A cone with a missing label. -/
/--
info: 7:55: error in definition bad of sketch ListAlg, at (tupling (head id)):
  a cone has one leg for each field of its target
  target: (record (head elem) (tail list))
  no leg at: tail
-/
#guard_msgs in
#eval over "  (def bad (-> elem (record (head elem) (tail list))) (tupling (head id)))"

/- A cone with an extra label. -/
/--
info: 7:43: error in definition bad of sketch ListAlg, at (tupling (head id) (extra id)):
  a cone has one leg for each field of its target
  target: (record (head elem))
  legs at labels the target lacks: extra
-/
#guard_msgs in
#eval over "  (def bad (-> elem (record (head elem))) (tupling (head id) (extra id)))"

/- A case that does not cover the variant. -/
/--
info: 8:28: error in definition bad of sketch ListAlg, at (cases (some single)):
  a case has one leg for each alternative of its source
  source: (variant (none (record)) (some elem))
  no leg at: none
-/
#guard_msgs in
#eval over "  (def single (-> elem list) (seq (tupling (head id) (tail (seq (tupling) nil))) cons))
  (def bad (-> Maybe list) (cases (some single)))"

/- A composite whose two halves meet at records differing only in a label. -/
/--
info: 8:44: error in definition bad of sketch ListAlg, at cons:
  expected source: (record (hd elem) (tail list))
  found source:    (record (head elem) (tail list))
  only in the expected: hd
  only in the found: head
-/
#guard_msgs in
#eval over "  (def bad (-> (record (head elem) (tail list)) list)
    (seq (tupling (hd .head) (tail .tail)) cons))"

/- A law between arrows of different types. -/
/--
info: 5:3: error in law bad of sketch Monoid:
  the two sides of a law must have one type
  left:  (-> (record) carrier)
  right: (-> (record (l carrier) (r carrier)) carrier)
-/
#guard_msgs in
#eval run "(sketch Monoid
  (ob carrier)
  (ar one (-> (record) carrier))
  (ar mul (-> (record (l carrier) (r carrier)) carrier))
  (law bad (= one mul)))"

/- A law whose side does not have the declared type. -/
/--
info: 4:36: error in law bad of sketch Monoid, at one:
  expected source: carrier
  found source:    (record)
-/
#guard_msgs in
#eval run "(sketch Monoid
  (ob carrier)
  (ar one (-> (record) carrier))
  (law bad (-> carrier carrier) (= one id)))"

/- A duplicate label, in an object expression and in a cone. -/
/--
info: 7:14: error in alias Bad of sketch ListAlg, at (record (x elem) (y list) (x list)):
  the label x occurs twice
-/
#guard_msgs in
#eval over "  (alias Bad (record (x elem) (y list) (x list)))"

/--
info: 7:40: error in definition bad of sketch ListAlg, at (tupling (x id) (x id)):
  the label x occurs twice
-/
#guard_msgs in
#eval over "  (def bad (-> elem (record (x elem))) (tupling (x id) (x id)))"

/- An unknown symbol: an object, an arrow, a sketch. -/
/--
info: 7:34: error in alias Bad of sketch ListAlg:
  unknown object lst: not an object symbol or an alias of this sketch, a listed object variable, or a data type
-/
#guard_msgs in
#eval over "  (alias Bad (record (x elem) (y lst)))"

/--
info: 7:32: error in definition bad of sketch ListAlg:
  unknown arrow singleton: neither an arrow symbol nor an earlier definition of this sketch
-/
#guard_msgs in
#eval over "  (def bad (-> elem list) (seq singleton id))"

/--
info: 1:1: error in over Monoid:
  unknown sketch Monoid
-/
#guard_msgs in
#eval run "(over Monoid (alias A (record)))"

/- An end that cannot be determined: the variant between the injection and the cone could be any
with an alternative `some`; nothing says which record the two sides of a law project from; an
identity alone has no ends. -/
/--
info: 7:45: error in definition undetermined of sketch ListAlg, at some.:
  its target cannot be determined: give it, as (to B f)
-/
#guard_msgs in
#eval over "  (def undetermined (-> elem (record)) (seq some. (tupling)))"

/--
info: 2:18: error in law bad of sketch S, at .x:
  its source cannot be determined: give it, as (from A f)
-/
#guard_msgs in
#eval run "(sketch S (ob a)
  (law bad (= .x .x)))"

/--
info: 2:3: error in law bad of sketch S, at id:
  its source cannot be determined: give it, as (from A f)
-/
#guard_msgs in
#eval run "(sketch S (ob a)
  (law bad (= id id)))"

/- Other names are another object. -/
/--
info: 7:61: error in definition bad of sketch ListAlg, at id:
  expected target: (variant (just elem) (none (record)))
  found target:    (variant (none (record)) (some elem))
  only in the expected: just
  only in the found: some
-/
#guard_msgs in
#eval over "  (def bad (-> Maybe (variant (just elem) (none (record)))) id)"

/- A projection out of a variant, and a case out of a record. -/
/--
info: 7:28: error in definition bad of sketch ListAlg, at .some:
  the source must be a record
  source: (variant (none (record)) (some elem))
-/
#guard_msgs in
#eval over "  (def bad (-> Maybe elem) .some)"

/--
info: 7:60: error in definition bad of sketch ListAlg, at (cases (none none.) (some some.)):
  the source must be a variant
  source: (record (none (record)) (some elem))
-/
#guard_msgs in
#eval over "  (def bad (-> (record (none (record)) (some elem)) Maybe) (cases (none none.) (some some.)))"

/- A name declared twice; an object symbol added over a sketch. -/
/--
info: 7:3: error in definition nil of sketch ListAlg:
  the arrow nil is already declared
-/
#guard_msgs in
#eval over "  (def nil (-> list list) id)"

/--
info: 7:7: error in over ListAlg:
  only alias, dia, def, data, theorem and admit may be added over a sketch
-/
#guard_msgs in
#eval over "  (ob nat)"

/-! ## The reader

S-expressions with comments, numerals and strings; errors with the form and the position. -/

/--
info: (a 1 "two words" (.x y.) ())
-/
#guard_msgs in
#eval sexps "(a 01 \"two words\" ; a comment
  (.x y.) ())"

/--
info: 2:9: syntax error: expected the type of an arrow symbol: (-> A B); found (-> a)
-/
#guard_msgs in
#eval run "(sketch S (ob a)
  (ar f (-> a)))"

/--
info: 2:27: syntax error: malformed proj: expected (proj l); found (proj)
-/
#guard_msgs in
#eval run "(sketch S (ob a)
  (def f (-> a a) (seq id (proj))))"

/--
info: 2:8: syntax error: expected an arrow name: a name other than id, ask and ev, which are forms; found id
-/
#guard_msgs in
#eval run "(sketch S (ob a)
  (def id (-> a a) id))"

/--
info: 2:19: syntax error: this parenthesis is never closed
-/
#guard_msgs in
#eval run "(sketch S (ob a)
  (def f (-> a a) (seq id"

/--
info: 1:18: syntax error: this closing parenthesis has no opening one
-/
#guard_msgs in
#eval run "(sketch S (ob a)))"

/--
info: 1:30: syntax error: this string is never closed
-/
#guard_msgs in
#eval run "(sketch S (ob a) (ar f (-> a \"a)))"

/--
info: 1:1: syntax error: expected a declaration: (sketch S item …), (extend S' S item …), (over S item …), (data T (X …) A), (host S (ob o HostType) … (ar s hostEntry) …), (model M (-> S T) (ob o A) … (ar s f) …), with (in E) after M if its arrows are in a context, (eval S f), (test M law f); found (module M)
-/
#guard_msgs in
#eval run "(module M)"

end Lawvere.Lang.Tests
