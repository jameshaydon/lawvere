import LawvereNext.Lang.Eval

/-!
# Tests of the evaluator

The example files under examples/lang/ with what `lawvere run` prints for them, pinned. A list
is printed in full, as the constructors it is built from. Then the
messages of the errors that hosts, models, data types and folds add. Lean's `#guard_msgs`
and `include_str` are used here only, to run the tool and compare its output.
-/

namespace Lawvere.Lang.EvalTests

def run (src : String) : IO Unit := IO.println (runSource src)

def check (src : String) : IO Unit := IO.println (report src)

def arith : String := "(sketch Arith
  (ob int)
  (ar zero (-> (record) int))
  (ar one (-> (record) int))
  (ar add (-> (record (l int) (r int)) int))
  (ar le (-> (record (l int) (r int)) (variant (false (record)) (true (record)))))
  (def succ (-> int int) (seq (tupling (l id) (r (seq (tupling) one))) add)))
"

def hosted : String := arith ++ "(host Arith (ob int Int) (ar zero 0) (ar one 1) (ar add Int.add) (ar le Int.le))
"

def monoid : String := "(sketch Monoid
  (ob carrier)
  (ar one (-> (record) carrier))
  (ar mul (-> (record (l carrier) (r carrier)) carrier))
  (law unitL (= (seq (tupling (l (seq (tupling) one)) (r id)) mul) id)))
"

def intAdd : String := hosted ++ monoid ++ "(model IntAdd (-> Monoid Arith) (ob carrier int) (ar one zero) (ar mul add))
"

def listAlg : String := "(sketch ListAlg
  (ob elem list)
  (ar nil (-> (record) list))
  (ar cons (-> (record (head elem) (tail list)) list)))
"

def lists : String := hosted ++ listAlg ++ "(over Arith (data List (free ListAlg (elem int)) (at list)))
"

def twoLists : String := lists ++ "(over Arith (data ListList (free ListAlg (elem List)) (at list)))
"

/-! ## The values of the examples

Each file is run whole: the values of its `eval` and `test` items in order, then its obligations
as tested. -/

/- Arith, and renaming the fields of a record: arith-lit, arith-add, arith-le-true,
arith-le-false, arith-case, rename. -/
/--
info: 3
7
(true. (record))
(false. (record))
1
(record (Y 2) (x 1))
-/
#guard_msgs in
#eval run (include_str "../../examples/lang/arith.lw")

/- The integers under addition as a model of Monoid, and a wrong model: monoid-mul,
monoid-double, monoid-cube; the two sides of each law at the samples the file gives, for IntAdd and for
Wrong; then every law at both models on the enumerated samples. The unit laws of Wrong fail,
first at 5 with left 6 and right 5. -/
/--
info: 7
10
15
the law assoc of Monoid at IntAdd, at (record (x 1) (y 2) (z 3)): left 6, right 6: holds
the law unitL of Monoid at IntAdd, at 5: left 5, right 5: holds
the law unitR of Monoid at IntAdd, at 5: left 5, right 5: holds
the law assoc of Monoid at Wrong, at (record (x 1) (y 2) (z 3)): left 6, right 6: holds
the law unitL of Monoid at Wrong, at 5: left 6, right 5: fails
the law unitR of Monoid at Wrong, at 5: left 6, right 5: fails
; laws at models, tested on samples: this is testing, not proof
; holds on 216 samples: the law assoc of Monoid at IntAdd
; holds on 6 samples: the law unitL of Monoid at IntAdd
; holds on 6 samples: the law unitR of Monoid at IntAdd
; holds on 216 samples: the law assoc of Monoid at Wrong
; fails: the law unitL of Monoid at Wrong, at 5: left 6, right 5
; fails: the law unitR of Monoid at Wrong, at 5: left 6, right 5
-/
#guard_msgs in
#eval run (include_str "../../examples/lang/monoid-model.lw")

/- The same file checked and not run: the models, and each obligation as data, its two sides
at the model, with their type there. -/
/--
info: (sketch Arith
  (ob int)
  (ar zero (-> (record) int))
  (ar one (-> (record) int))
  (ar add (-> (record (l int) (r int)) int))
  (ar le (-> (record (l int) (r int)) (variant (false (record)) (true (record)))))
  (host (ob int Int) (ar zero 0) (ar one 1) (ar add Int.add) (ar le Int.le))
  (def succ (-> int int) (seq (tupling (l id) (r (seq (tupling) one))) add)))
(sketch Monoid
  (ob carrier)
  (ar one (-> (record) carrier))
  (ar mul (-> (record (l carrier) (r carrier)) carrier))
  (def double (-> carrier carrier) (seq (tupling (l id) (r id)) mul))
  (def cube (-> (record (x carrier)) carrier) (seq (tupling (l (seq (tupling (l .x) (r .x)) mul)) (r .x)) mul))
  (law assoc (-> (record (x carrier) (y carrier) (z carrier)) carrier) (= (seq (tupling (l (seq (tupling (l .x) (r .y)) mul)) (r .z)) mul) (seq (tupling (l .x) (r (seq (tupling (l .y) (r .z)) mul))) mul)))
  (law unitL (-> carrier carrier) (= (seq (tupling (l (seq (tupling) one)) (r id)) mul) id))
  (law unitR (-> carrier carrier) (= (seq (tupling (l id) (r (seq (tupling) one))) mul) id)))
(model IntAdd (-> Monoid Arith) (ob carrier int) (ar one zero) (ar mul add))
(model Wrong (-> Monoid Arith) (ob carrier int) (ar one one) (ar mul add))
; not decided: the law assoc of Monoid is stated, not proved
; not decided: the law unitL of Monoid is stated, not proved
; not decided: the law unitR of Monoid is stated, not proved
; not decided: the law assoc of Monoid at IntAdd: (= (at IntAdd (seq (tupling (l (seq (tupling (l .x) (r .y)) mul)) (r .z)) mul)) (at IntAdd (seq (tupling (l .x) (r (seq (tupling (l .y) (r .z)) mul))) mul))) : (-> (record (x int) (y int) (z int)) int)
; not decided: the law unitL of Monoid at IntAdd: (= (at IntAdd (seq (tupling (l (seq (tupling) one)) (r id)) mul)) (at IntAdd id)) : (-> int int)
; not decided: the law unitR of Monoid at IntAdd: (= (at IntAdd (seq (tupling (l id) (r (seq (tupling) one))) mul)) (at IntAdd id)) : (-> int int)
; not decided: the law assoc of Monoid at Wrong: (= (at Wrong (seq (tupling (l (seq (tupling (l .x) (r .y)) mul)) (r .z)) mul)) (at Wrong (seq (tupling (l .x) (r (seq (tupling (l .y) (r .z)) mul))) mul))) : (-> (record (x int) (y int) (z int)) int)
; not decided: the law unitL of Monoid at Wrong: (= (at Wrong (seq (tupling (l (seq (tupling) one)) (r id)) mul)) (at Wrong id)) : (-> int int)
; not decided: the law unitR of Monoid at Wrong: (= (at Wrong (seq (tupling (l id) (r (seq (tupling) one))) mul)) (at Wrong id)) : (-> int int)
-/
#guard_msgs in
#eval check (include_str "../../examples/lang/monoid-model.lw")

/- Lists of integers: list-literal [1, 2, 3], list-sum, list-length, list-head,
list-head-nil, list-map-succ [2, 3, 4], list-fold-seq, list-fusion. -/
/--
info: (cons (record (head 1) (tail (cons (record (head 2) (tail (cons (record (head 3) (tail (nil (record)))))))))))
6
3
(some. 1)
(none. (record))
(cons (record (head 2) (tail (cons (record (head 3) (tail (cons (record (head 4) (tail (nil (record)))))))))))
9
9
-/
#guard_msgs in
#eval run (include_str "../../examples/lang/list-folds.lw")

/- A list of lists: nested-literal [[1, 2], [3]], append, nested-flatten and
list-monoid-mul, each [1, 2, 3]; then the laws of Monoid at lists under append. -/
/--
info: (cons (record (head (cons (record (head 1) (tail (cons (record (head 2) (tail (nil (record))))))))) (tail (cons (record (head (cons (record (head 3) (tail (nil (record)))))) (tail (nil (record))))))))
(cons (record (head 1) (tail (cons (record (head 2) (tail (cons (record (head 3) (tail (nil (record)))))))))))
(cons (record (head 1) (tail (cons (record (head 2) (tail (cons (record (head 3) (tail (nil (record)))))))))))
(cons (record (head 1) (tail (cons (record (head 2) (tail (cons (record (head 3) (tail (nil (record)))))))))))
; laws at models, tested on samples: this is testing, not proof
; holds on 343 samples: the law assoc of Monoid at ListMonoid
; holds on 7 samples: the law unitL of Monoid at ListMonoid
; holds on 7 samples: the law unitR of Monoid at ListMonoid
-/
#guard_msgs in
#eval run (include_str "../../examples/lang/nested-lists.lw")

/- Naturals with a unary successor: nat-two, nat-count, and nat-double as a natural
and counted. -/
/--
info: (succ (succ (zero (record))))
2
(succ (succ (succ (succ (zero (record))))))
4
-/
#guard_msgs in
#eval run (include_str "../../examples/lang/naturals.lw")

/- A data type with two sorts, and folds out of each of its objects. -/
/--
info: (node (record (kids (more (record (first (node (record (kids (none (record))) (label 2)))) (rest (more (record (first (node (record (kids (none (record))) (label 3)))) (rest (none (record))))))))) (label 1)))
3
6
2
-/
#guard_msgs in
#eval run (include_str "../../examples/lang/rose-trees.lw")

/-! ## Names with several declarations

A constructor shares its name with the constructors of other data types of the same sketch,
and may share it with a symbol or a definition. Its ends tell which is meant. -/

/- The full name of a constructor, a target given by `to`, and a target found from a cone. -/
/--
info: (nil (record))
(nil (record))
(cons (record (head (nil (record))) (tail (nil (record)))))
-/
#guard_msgs in
#eval run (twoLists ++ "(eval Arith List.nil)
(eval Arith (to ListList nil))
(eval Arith (seq (tupling (head nil) (tail nil)) ListList.cons))")

/- Nothing says which `nil`. -/
/--
info: 15:13: error in eval over Arith, at nil:
  it has several declarations, and its ends do not decide between them: give one, as (from A f) or (to B f)
  here: (-> (record) _)
  declared: (-> (record) List)
  declared: (-> (record) ListList)
-/
#guard_msgs in
#eval run (twoLists ++ "(eval Arith nil)")

/- No `nil` has these ends. -/
/--
info: 15:36: error in definition bad of sketch Arith, at nil:
  it has several declarations, and none has these ends
  here: (-> int List)
  declared: (-> (record) List)
  declared: (-> (record) ListList)
-/
#guard_msgs in
#eval run (twoLists ++ "(over Arith (def bad (-> int List) nil))")

/- Two objects bound to Int: the target of a numeral is found from where it stands, and must be. -/
/--
info: 7
-/
#guard_msgs in
#eval run "(sketch Two (ob a b) (ar add (-> (record (l a) (r b)) a)))
(host Two (ob a Int) (ob b Int) (ar add Int.add))
(eval Two (seq (tupling (l 3) (r 4)) add))"

/--
info: 3:11: error in eval over Two, at 3:
  it has several declarations, and its ends do not decide between them: give one, as (from A f) or (to B f)
  here: (-> (record) _)
  declared: (-> (record) a)
  declared: (-> (record) b)
-/
#guard_msgs in
#eval run "(sketch Two (ob a b) (ar add (-> (record (l a) (r b)) a)))
(host Two (ob a Int) (ob b Int) (ar add Int.add))
(eval Two 3)"

/-! ## Laws of a hosted sketch

A law that a hosted sketch states is a claim about the host, tested like a law at a model. -/

/- Addition commutes on the samples; subtraction does not. -/
/--
info: the law subComm of Comm at its host, at (record (l 1) (r 2)): left -1, right 1: fails
; laws at models, tested on samples: this is testing, not proof
; holds on 36 samples: the law addComm of Comm at its host
; fails: the law subComm of Comm at its host, at (record (l 5) (r 0)): left 5, right -5
-/
#guard_msgs in
#eval run "(sketch Comm
  (ob int)
  (ar add (-> (record (l int) (r int)) int))
  (ar sub (-> (record (l int) (r int)) int))
  (law addComm (= add (seq (tupling (l .r) (r .l)) add)))
  (law subComm (= sub (seq (tupling (l .r) (r .l)) sub))))
(host Comm (ob int Int) (ar add Int.add) (ar sub Int.sub))
(test Comm subComm (tupling (l 1) (r 2)))"

/-! ## Rejected: hosts -/

/- An unknown host entry. -/
/--
info: 8:49: error in host of Arith:
  unknown host entry Int.plus
  the host has: a numeral, Int.add, Int.sub, Int.mul, Int.le
-/
#guard_msgs in
#eval run (arith ++ "(host Arith (ob int Int) (ar zero 0) (ar one 1) (ar add Int.plus) (ar le Int.le))")

/- A host type that disagrees with the symbol's type: `add` goes into `int`, `Int.le` into a variant. -/
/--
info: 8:49: error in host of Arith:
  the host entry Int.le does not have the type of add
  add, at the host: (-> (record (l Int) (r Int)) Int)
  Int.le: (-> (record (l Int) (r Int)) (variant (false (record)) (true (record))))
-/
#guard_msgs in
#eval run (arith ++ "(host Arith (ob int Int) (ar zero 0) (ar one 1) (ar add Int.le) (ar le Int.le))")

/- An unknown host type. -/
/--
info: 8:13: error in host of Arith:
  unknown host type Nat
  the host has: Int
-/
#guard_msgs in
#eval run (arith ++ "(host Arith (ob int Nat) (ar zero 0) (ar one 1) (ar add Int.add) (ar le Int.le))")

/- Symbols left unbound, and a binding of no symbol. -/
/--
info: 8:1: error in host of Arith:
  each arrow symbol of Arith is bound exactly once
  not bound: add, le
  not arrow symbols of Arith: plus
-/
#guard_msgs in
#eval run (arith ++ "(host Arith (ob int Int) (ar zero 0) (ar one 1) (ar plus Int.add))")

/- A numeral, and a value, need a host. -/
/--
info: 8:42: error in definition three of sketch Arith, at 3:
  a numeral needs an object of this sketch bound to the host type Int
-/
#guard_msgs in
#eval run (arith ++ "(over Arith (def three (-> (record) int) 3))")

/--
info: 8:1: error in eval over Arith:
  the sketch Arith has no host
  only an arrow of a hosted sketch has a value
-/
#guard_msgs in
#eval run (arith ++ "(eval Arith zero)")

/-! ## Rejected: models -/

/- An image of the wrong type: `mul` goes into `carrier`, which is sent to `int`. -/
/--
info: 14:69: error in the image of mul in model Bad, at le:
  expected target: int
  found target:    (variant (false (record)) (true (record)))
-/
#guard_msgs in
#eval run (hosted ++ monoid ++ "(model Bad (-> Monoid Arith) (ob carrier int) (ar one zero) (ar mul le))")

/- A symbol with no image. -/
/--
info: 14:1: error in model Bad:
  each arrow symbol of Monoid is bound exactly once
  not bound: mul
-/
#guard_msgs in
#eval run (hosted ++ monoid ++ "(model Bad (-> Monoid Arith) (ob carrier int) (ar one zero))")

/- A target with no host. -/
/--
info: 13:1: error in model Bad:
  the sketch Arith has no host
  the target of a model of a sketch with laws is a hosted sketch: its laws are tested there
-/
#guard_msgs in
#eval run (arith ++ monoid ++ "(model Bad (-> Monoid Arith) (ob carrier int) (ar one zero) (ar mul add))")

/- Inside `(at M …)` stands an expression of the source of M, checked there on its own. -/
/--
info: 15:31: error in eval over Arith, in the expression of Monoid at IntAdd:
  unknown arrow add: neither an arrow symbol nor an earlier definition of this sketch
-/
#guard_msgs in
#eval run (intAdd ++ "(eval Arith (seq 5 (at IntAdd add)))")

/--
info: 15:20: error in eval over Arith, in the expression of Monoid at IntAdd, at id:
  its source cannot be determined: give it, as (from A f)
-/
#guard_msgs in
#eval run (intAdd ++ "(eval Arith (seq 5 (at IntAdd id)))")

/- A test names a law that the model owes, and gives a sample of the law's source. -/
/--
info: 15:1: error in test of assoc at IntAdd:
  IntAdd owes no law assoc: it is not a model of a sketch with that law
-/
#guard_msgs in
#eval run (intAdd ++ "(test IntAdd assoc 5)")

/--
info: 15:20: error in test of unitL at IntAdd, at (tupling (x 5)):
  the target must be a record
  target: int
-/
#guard_msgs in
#eval run (intAdd ++ "(test IntAdd unitL (tupling (x 5)))")

/-! ## Rejected: data types -/

/- A data declaration on a sketch with a law. -/
/--
info: 14:13: error in data type M of sketch Arith:
  a data type is free on a sketch without laws
  Monoid has: unitL
-/
#guard_msgs in
#eval run (hosted ++ monoid ++ "(over Arith (data M (free Monoid) (at carrier)))")

/- A constructor into a parameter. -/
/--
info: 10:13: error in data type P of sketch Arith:
  the constructor point of Pointed has target elem
  the target of a constructor is a sort that the data type defines, not a parameter or an expression
-/
#guard_msgs in
#eval run (hosted ++ "(sketch Pointed (ob elem list) (ar point (-> (record) elem)) (ar nil (-> (record) list)))
(over Arith (data P (free Pointed (elem int)) (at list)))")

/- A sort that is neither a parameter nor given an object. -/
/--
info: 13:13: error in data type L of sketch Arith:
  each sort of ListAlg that is not a parameter is given the object it defines, once
  not given: elem
-/
#guard_msgs in
#eval run (hosted ++ listAlg ++ "(over Arith (data L (free ListAlg) (at list)))")

/- A data type extends a hosted sketch. -/
/--
info: 12:13: error in data type L of sketch Arith:
  the sketch Arith has no host
  a data type extends a hosted sketch
-/
#guard_msgs in
#eval run (arith ++ listAlg ++ "(over Arith (data L (free ListAlg (elem int)) (at list)))")

/-! ## Rejected: folds -/

/- A fold with a missing leg. -/
/--
info: 14:36: error in definition sum of sketch Arith, at (fold List (nil zero)):
  a fold has one leg for each constructor of List
  no leg at: cons
-/
#guard_msgs in
#eval run (lists ++ "(over Arith (def sum (-> List int) (fold List (nil zero))))")

/- A leg at a name that is no constructor. -/
/--
info: 14:36: error in definition sum of sketch Arith, at (fold List (nil zero) (cons .tail) (snoc id)):
  a fold has one leg for each constructor of List
  legs at names that are not constructors: snoc
-/
#guard_msgs in
#eval run (lists ++ "(over Arith (def sum (-> List int) (fold List (nil zero) (cons .tail) (snoc id))))")

/- A fold leg of the wrong type: the leg for `cons` must go into `int`, the target of the fold. -/
/--
info: 14:99: error in definition sum of sketch Arith, at le:
  expected target: int
  found target:    (variant (false (record)) (true (record)))
-/
#guard_msgs in
#eval run (lists ++ "(over Arith (def sum (-> List int) (fold List (nil zero) (cons (seq (tupling (l .head) (r .tail)) le)))))")

/- The source of a leg is the constructor's domain with the fold's target in place of the data type. -/
/--
info: 14:64: error in definition sum of sketch Arith, at .rest:
  the source has no field rest
  source: (record (head int) (tail int))
-/
#guard_msgs in
#eval run (lists ++ "(over Arith (def sum (-> List int) (fold List (nil zero) (cons .rest))))")

/- A fold in the empty context reads no point. -/
/--
info: 14:52: error in definition sum of sketch Arith, at ask:
  expected target: int
  found target:    (record)
-/
#guard_msgs in
#eval run (lists ++ "(over Arith (def sum (-> List int) (fold List (nil ask) (cons .tail))))")

/- A fold goes out of an object that a data type defines. -/
/--
info: 14:35: error in definition sum of sketch Arith, at (fold int (nil zero)):
  no data type is named int, and none of this sketch defines an object int
-/
#guard_msgs in
#eval run (lists ++ "(over Arith (def sum (-> int int) (fold int (nil zero))))")

/- Programs that read a context: add-total, clamp, and filter at a predicate that reads the
context, at its threshold. -/
/--
info: (cons (record (head 10) (tail (cons (record (head 14) (tail (cons (record (head 12) (tail (nil (record)))))))))))
(nil (record))
(cons (record (head 2) (tail (cons (record (head 4) (tail (cons (record (head 3) (tail (nil (record)))))))))))
(cons (record (head 5) (tail (cons (record (head 3) (tail (nil (record))))))))
(cons (record (head 1) (tail (cons (record (head 5) (tail (cons (record (head 3) (tail (nil (record)))))))))))
(nil (record))
-/
#guard_msgs in
#eval run (include_str "../../examples/lang/context-eval.lw")


/-! ## Diagrams, limits and colimits

A limit with an edge in a hosted sketch: its cone, the leg along the edge filled in and printed;
a split; a discrete diagram, which is a record. Then the errors of diagrams, cones and splits. -/

/--
info: (sketch Ints
  (ob int)
  (alias Bool (variant (false (record)) (true (record))))
  (ar zero (-> (record) int))
  (ar one (-> (record) int))
  (ar add (-> (record (l int) (r int)) int))
  (ar le (-> (record (l int) (r int)) (variant (false (record)) (true (record)))))
  (dia Doubles (vertex a int) (vertex b int) (edge a b double))
  (dia Fork (vertex a int) (vertex b int) (edge a b double) (edge a b (seq (tupling (l id) (r (seq (tupling) zero))) add)))
  (host (ob int Int) (ar zero 0) (ar one 1) (ar add Int.add) (ar le Int.le))
  (def double (-> int int) (seq (tupling (l id) (r id)) add))
  (def isPos (-> int (variant (false (record)) (true (record)))) (seq (tupling (l (seq (tupling) one)) (r id)) le))
  (def twice (-> int (lim Doubles)) (mediate (cone Doubles (a id) (b (seq id double)))))
  (def parts (-> int (variant (false (lim (diagram (vertex o (variant (false (record)) (true (record)))) (vertex x int) (vertex y (record)) (edge x o isPos) (edge y o false.)))) (true (lim (diagram (vertex o (variant (false (record)) (true (record)))) (vertex x int) (vertex y (record)) (edge x o isPos) (edge y o true.)))))) (split isPos))
  (def pair (-> int (record (u int) (v int))) (mediate (cone (diagram (vertex u int) (vertex v int)) (u id) (v double)))))
(over
  (dia Glued (vertex a (variant (false (record)) (true (record)))) (vertex b (variant (false (record)) (true (record)))) (edge a b id)))
(sketch Glue
  (host)
  (law same (-> (variant (false (record)) (true (record))) (colim Glued)) (= (coleg Glued a) (coleg Glued b))))
; not decided: the law same of Glue is stated, not proved
; not decided: the law same of Glue at its host: (= (coleg Glued a) (coleg Glued b)) : (-> (variant (false (record)) (true (record))) (colim Glued))
-/
#guard_msgs in
#eval check (include_str "../../examples/lang/diagrams.lw")

/--
info: (record (a 3) (b 6))
6
(true. (record (o (true. (record))) (x 3) (y (record))))
(false. (record (o (false. (record))) (x 0) (y (record))))
6
the law same of Glue at its host, at (true. (record)): left (a. (true. (record))), right (b. (true. (record))): not compared, a colimit with edges
; laws at models, tested on samples: this is testing, not proof
; not tested: the law same of Glue at its host: its values are of a colimit with edges, which samples do not compare
-/
#guard_msgs in
#eval run (include_str "../../examples/lang/diagrams.lw")

def diagrams : String := "(data Nat () (variant (zero (record)) (succ Nat)))
(def plusTwo (-> Nat Nat) (seq succ succ))
(dia P (vertex a Nat) (vertex b Nat) (edge a b id) (edge a b plusTwo))
(dia Q (vertex a Nat) (vertex b Nat) (vertex c Nat) (edge a b succ))
"

/- A name that is no diagram. -/
/--
info: 5:33: error in definition x:
  unknown diagram R: no dia of this sketch, the sketch it extends or the top level
-/
#guard_msgs in
#eval check (diagrams ++ "(def x (-> Nat Nat) (seq (coleg R b) id))")

/- Legs that do not reach every vertex along the edges. -/
/--
info: 5:25: error in definition x, at (mediate (cone Q (a id))):
  no leg is given at or found along the edges for: c
  the legs given, followed along the edges in the order written, reach every vertex
-/
#guard_msgs in
#eval check (diagrams ++ "(def x (-> Nat (lim Q)) (mediate (cone Q (a id))))")

/- A leg at a label that is no vertex. -/
/--
info: 5:25: error in definition m, at (mediate (cone P (c id))):
  c is not a vertex of P
-/
#guard_msgs in
#eval check (diagrams ++ "(def m (-> Nat (lim P)) (mediate (cone P (c id))))")

/- tupling into a limit with edges: its cone would owe them. -/
/--
info: 5:25: error in definition x, at (tupling (a id) (b succ) (c id)):
  the target is (lim Q), of a diagram with edges
  its cone is written (mediate (cone D (l f) …)), which owes the equations of the edges
-/
#guard_msgs in
#eval check (diagrams ++ "(def x (-> Nat (lim Q)) (tupling (a id) (b succ) (c id)))")

/- A cone that owes is admitted with a definition, never assumed in a law. -/
/--
info: 5:36: error in law l of sketch L:
  a law is assumed, not proved: a cone or cocone that owes its edges is written in a definition
-/
#guard_msgs in
#eval check (diagrams ++ "(sketch L (ob X) (ar g (-> Nat X)) (law l (= (seq (coleg P b) (mediate (cocone P (b g)))) g)))")

/- A diagram is closed: no object variable. -/
/--
info: 5:21: error in definition x, at a diagram:
  the vertex a mentions an object variable
  a diagram is closed: declare it over a sketch, whose object symbols stand for its parameters
-/
#guard_msgs in
#eval check (diagrams ++ "(def x (X) (-> (lim (diagram (vertex a X) (vertex b X) (edge a b id))) X) (leg (diagram (vertex a X) (vertex b X) (edge a b id)) a))")

/- An edge between vertices. -/
/--
info: 5:25: error in diagram Bad, at the diagram Bad:
  the edge from a to b: b is not a vertex
-/
#guard_msgs in
#eval check (diagrams ++ "(dia Bad (vertex a Nat) (edge a b succ))")

/- An edge is an arrow of the empty context, after translation along the model and expanding definitions: here the predicate p reads the point. -/
/--
info: 7:30: error in definition g, at (at ((X Nat) (p (seq ask succ))) f):
  an edge of D uses a symbol whose image here reads the context
  an edge is an arrow of the empty context
-/
#guard_msgs in
#eval check (diagrams ++ "(sketch Pred (ob X) (ar p (-> X X)))
(over Pred (dia D (vertex a X) (vertex b X) (edge a b p)) (def f (-> X X) (seq (mediate (cone D (a id))) (leg D a))))
(def g (in Nat) (-> Nat Nat) (at ((X Nat) (p (seq ask succ))) f))")

/- A diagram whose edges the model moves is not at the ends of at. -/
/--
info: 7:79: error in definition g, at (at ((X Nat) (p succ)) f):
  its ends hold the diagram D, whose edges use symbols of Pred that the model sends elsewhere
  a diagram at a model is not in the prototype at the ends of at
-/
#guard_msgs in
#eval check (diagrams ++ "(sketch Pred (ob X) (ar p (-> X X)))
(over Pred (dia D (vertex a X) (vertex b X) (edge a b p)) (def f (-> (lim D) X) (leg D a)))
(def g (-> (lim (diagram (vertex a Nat) (vertex b Nat) (edge a b succ))) Nat) (at ((X Nat) (p succ)) f))")

/- split needs an arrow into a variant. -/
/--
info: 5:21: error in definition s, at (split succ):
  the target must be a variant
  target: Nat
-/
#guard_msgs in
#eval check (diagrams ++ "(def s (-> Nat Nat) (split succ))")

/- A data type in a vertex of a diagram in its own body, where an exponential may hide it. -/
/--
info: 5:1: error in data type Bad:
  the data type Bad occurs in a vertex of a diagram in its own body: not in the prototype
-/
#guard_msgs in
#eval check (diagrams ++ "(data Bad () (variant (roll (lim (diagram (vertex a (=> Bad Nat)) (edge a a id))))))")

/- A data type's diagram names no definition: a data type is not admitted, and a definition may not be. -/
/--
info: 5:92: error in data type Box:
  an edge in the body of the data type Box names a definition: a data type's diagrams are of constructors and primitives
-/
#guard_msgs in
#eval check (diagrams ++ "(def bad (-> (record) Nat) zero) (dia K (vertex a (record)) (vertex b Nat) (edge a b bad)) (data Box () (variant (box (lim K))))")

/- An edge reaching a context-reading image through a model in between is refused too. -/
/--
info: 5:322: error in definition g, at (at ((Z Nat) (q (seq ask (cases (false true.) (true false.))))) via):
  an edge of Gr uses a symbol whose image here reads the context
  an edge is an arrow of the empty context
-/
#guard_msgs in
#eval check (diagrams ++ "(alias Bo (variant (false (record)) (true (record)))) (sketch Pr (ob X) (ar p (-> X Bo)) (dia Gr (vertex a X) (vertex b Bo) (edge a b p)) (def test (-> X Bo) (seq (mediate (cone Gr (a id))) (leg Gr b)))) (sketch Qs (ob Z) (ar q (-> Z Bo))) (over Qs (def via (-> Z Bo) (at ((X Z) (p q)) test))) (def g (in Bo) (-> Nat Bo) (at ((Z Nat) (q (seq ask (cases (false true.) (true false.))))) via))")

/- A data type free on a sketch whose field is a limit with edges: refused after the parameters are put in, where it would hide its edge in an object symbol. -/
/--
info: 5:84: error in data type Box of sketch H:
  the constructor box of BoxF has a diagram in its domain: not in the prototype
-/
#guard_msgs in
#eval check (diagrams ++ "(sketch BoxF (ob Field Sort) (ar box (-> Field Sort))) (sketch H) (host H) (over H (data Box (free BoxF (Field (lim P))) (at (Sort Box))))")

/- A data type in an edge of a diagram in its own body, where it has no constructor yet. -/
/--
info: 5:1: error in data type Bad:
  the data type Bad occurs in an edge of a diagram in its own body: not in the prototype
-/
#guard_msgs in
#eval check (diagrams ++ "(data Bad () (variant (mk (lim (diagram (vertex a (record)) (vertex b (record)) (edge a b (seq (curry (seq .2 (to (variant) (fold Bad (cases))))) (tupling))))))))")

/- A definition at a model whose context holds a diagram over a symbol the model moves: refused,
as at its source and target. -/
/--
info: 5:320: error in theorem refl of sketch H, at (at M g):
  its ends hold the diagram K, whose edges use symbols of S that the model sends elsewhere
  a diagram at a model is not in the prototype at the ends of at
-/
#guard_msgs in
#eval check (diagrams ++ "(alias Bo (variant (false (record)) (true (record)))) (sketch S (ob X) (ar p (-> X Bo)) (dia K (vertex a X) (vertex b Bo) (edge a b p)) (def g (in (lim K)) (-> (record) Bo) (seq (tupling) true.))) (sketch H) (host H) (model M (-> S H) (ob X Bo) (ar p (cases (false true.) (true false.)))) (over H (theorem refl (= (run (at M g)) (run (at M g)))))")

/- A model in place of a definition at a data type of another sketch, where this sketch has one of
the same name (inplace-data-name-capture): refused, where it ran to a value of an empty type. -/
/--
info: 1:404: error in definition pt of sketch H1, at (at () H0.mk):
  H0.mk is at T, which a data type of H0 defines: H1 does not have it from H0, and a model in place does not move a data type
-/
#guard_msgs in
#eval check "(alias Bo (variant (false (record)) (true (record)))) (data Void () (variant (loop Void))) (sketch BoxF (ob Field Sort) (ar box (-> Field Sort))) (sketch H0) (host H0) (over H0 (data T (free BoxF (Field Bo)) (at (Sort T))) (def mk (-> Bo T) box)) (sketch H1) (host H1) (over H1 (data T (free BoxF (Field Void)) (at (Sort T))) (def un (-> T Void) (fold T (box id))) (def pt (-> (record) Void) (seq true. (at () H0.mk) un)))"

/- The same in one sketch, the model moving an object symbol the data type is made over: refused. -/
/--
info: 1:334: error in definition pt of sketch H, at (at ((X Bo)) mk):
  mk is at T, which a data type of H defines over the object symbols of H: the model moves X, and a model in place does not move a data type
-/
#guard_msgs in
#eval check "(alias Bo (variant (false (record)) (true (record)))) (data Void () (variant (loop Void))) (sketch BoxF (ob Field Sort) (ar box (-> Field Sort))) (sketch H (ob X)) (host H (ob X Int)) (over H (data T (free BoxF (Field X)) (at (Sort T))) (def mk (-> X T) box) (def un (-> T X) (fold T (box id))) (def pt (-> (record) Void) (seq true. (at ((X Bo)) mk) (at ((X Void)) un))))"

/- A diagram at the ends of a definition at a model, its edge a definition of a source with object
symbols only (ends-def-edge-object-symbol): refused, where it was an ill-typed emission. -/
/--
info: 1:300: error in theorem ctx-ok of sketch H, at (at M g):
  its ends hold the diagram K, whose edges use symbols of S that the model sends elsewhere
  a diagram at a model is not in the prototype at the ends of at
-/
#guard_msgs in
#eval check "(alias Bo (variant (false (record)) (true (record)))) (sketch S (ob X) (def k (-> (record) Bo) true.) (dia K (vertex a (record)) (vertex b Bo) (edge a b k)) (def g (in (lim K)) (-> (record) Bo) (seq (tupling) true.))) (sketch H) (host H) (model M (-> S H) (ob X Bo)) (over H (theorem ctx-ok (= (run (at M g)) (seq (tupling) true.))))"

/- An edge reaching a moved symbol through the images of a model in place
(inplace-image-hides-moved-symbol): refused, where it was an ill-typed emission. -/
/--
info: 1:353: error in theorem refl of sketch H, at (at M g):
  its ends hold the diagram K, whose edges use symbols of S that the model sends elsewhere
  a diagram at a model is not in the prototype at the ends of at
-/
#guard_msgs in
#eval check "(alias Bo (variant (false (record)) (true (record)))) (sketch F (ar q (-> Bo Bo)) (def f (-> Bo Bo) q)) (sketch S (ar p (-> Bo Bo)) (dia K (vertex a Bo) (vertex b Bo) (edge a b id) (edge a b (at ((q p)) F.f))) (def g (-> (lim K) Bo) (leg K a))) (sketch H) (host H) (model M (-> S H) (ar p (cases (false true.) (true false.)))) (over H (theorem refl (= (at M g) (at M g))))"

/- A definition of another sketch is evaluated with its own data types, not those of the same
name where it is used. -/
/--
info: (true. (record))
-/
#guard_msgs in
#eval run "(alias B (variant (false (record)) (true (record)))) (sketch BoxF (ob Field Sort) (ar box (-> Field Sort))) (sketch H0) (host H0) (over H0   (data T (free BoxF (Field B)) (at (Sort T)))   (def roundtrip (-> B B) (seq box (fold T (box id))))) (sketch BoxR (ob Sort) (ar box (-> Sort Sort))) (sketch H1) (host H1) (over H1   (data T (free BoxR) (at (Sort T)))   (def pt (-> (record) B) (seq true. (at () H0.roundtrip)))) (eval H1 pt)"

/- A data type of the sketch inside an edge at the ends, at a model in place moving an object symbol:
refused like one at the ends themselves. -/
/--
info: 1:325: error in theorem moved of sketch H, at (at ((X Bo)) g):
  g is at T, which a data type of H defines over the object symbols of H: the model moves X, and a model in place does not move a data type
-/
#guard_msgs in
#eval check "(alias Bo (variant (false (record)) (true (record)))) (sketch BoxF (ob Field Sort) (ar box (-> Field Sort))) (sketch H (ob X)) (host H (ob X Int)) (over H (data T (free BoxF (Field X)) (at (Sort T))) (dia K (vertex a X) (vertex b X) (edge a b (seq box (fold T (box id))))) (def g (-> (lim K) X) (leg K a)) (theorem moved (= (at ((X Bo)) g) (at ((X Bo)) g))))"

/- An in-place application's ends are the definition's signature at the caller's objects and
translated along the model at once: an image that is a variable of the caller named like the
definition's variable is not captured, so a use at other ends is refused. -/
/--
info: 1:153: error in definition g of sketch H, at (at ((X a)) F.k):
  expected source: (tuple (variant (false (record)) (true (record))) (variant (false (record)) (true (record))))
  found source:    (tuple a _)
-/
#guard_msgs in
#eval check "(alias B (variant (false (record)) (true (record)))) (sketch F (ob X) (def k (a) (-> (tuple X a) a) .2)) (sketch H (ob Y) (def g (a) (-> (tuple B B) B) (at ((X a)) F.k)))"

/- check says what a definition's cone owes and what uses it, and run marks a value through it: none is
admitted until prove proves the cone's equations (here false: zero is not one, the limit empty). -/
def owing : String := "(sketch N (ob I) (ar zero (-> (record) I)) (ar one (-> (record) I))) (host N (ob I Int) (ar zero 0) (ar one 1)) (over N (dia E (vertex a (record)) (vertex b I) (edge a b zero) (edge a b one)) (def w (-> (record) (lim E)) (mediate (cone E (a (tupling))))) (def use (-> (record) I) (seq w (leg E b)))) (eval N (seq use))"

/--
info: ; not decided: N.w owes the cone over E, (edge a b one): (= (seq (tupling) one) (seq (tupling) zero)) : (-> (record) I); not admitted until lawvere prove proves it
; not decided: N.use uses N.w, which owes equations; not admitted until lawvere prove admits that
0; it uses N.w, which owes equations: not admitted until lawvere prove admits it
-/
#guard_msgs in
#eval do
  match checkSource owing with
  | .ok c => IO.println ("\n".intercalate (c.owingLines ++ c.results))
  | .error e => IO.println e.show

/- A name qualified by the sketch being declared is found there too, so a
definition of another sketch named so literally makes it ambiguous, as after the sketch
(qualified-local-selects-other). -/
/--
info: 1:172: error in theorem C-looks-qualified of sketch S, at (at () S.k):
  several sketches define S.k: Other, S; write S.S.k
-/
#guard_msgs in
#eval check "(alias B (variant (false (record)) (true (record)))) (sketch Other (def S.k (-> (record) B) false.)) (sketch S (def k (-> (record) B) true.) (theorem C-looks-qualified (= (at () S.k) false.)))"

/- check says both what a definition owes and what it uses that owes (mixed-debt); run marks a test
and a law tested at its host computed through a definition that owes (unchecked-test-value). -/
/--
info: ; not decided: bad owes the cone over Empty, (edge u v false.): (= (seq (tupling) false.) (seq (tupling) true.)) : (-> (record) (variant (false (record)) (true (record)))); not admitted until lawvere prove proves it
; not decided: mixed owes the cone over Equal, (edge u v id): (= (seq id id) (seq id id)) : (-> (variant (false (record)) (true (record))) (variant (false (record)) (true (record)))); not admitted until lawvere prove proves it
; not decided: mixed uses bad, which owes equations; not admitted until lawvere prove admits that
the law fake of S at its host, at (record): left (true. (record)), right (true. (record)): holds; it uses S.w, which owes equations: not admitted until lawvere prove admits it
; laws at models, tested on samples: this is testing, not proof
; holds on 1 samples: the law fake of S at its host; it uses S.w, which owes equations: not admitted until lawvere prove admits it
-/
#guard_msgs in
#eval do
  match checkSource "(alias B (variant (false (record)) (true (record)))) (dia Empty (vertex u (record)) (vertex v B) (edge u v true.) (edge u v false.)) (dia Equal (vertex u B) (vertex v B) (edge u v id) (edge u v id)) (def bad (-> (record) (lim Empty)) (mediate (cone Empty (u (tupling))))) (def mixed (-> (record) (lim Equal)) (seq bad (leg Empty v) (mediate (cone Equal (u id)))))" with
  | .ok c => c.owingLines.forM IO.println
  | .error e => IO.println e.show
  match checkSource "(alias B (variant (false (record)) (true (record)))) (sketch S (dia E (vertex a (record)) (vertex b B) (edge a b true.) (edge a b false.)) (def w (-> (record) (lim E)) (mediate (cone E (a (tupling))))) (law fake (-> (record) B) (= (seq w (leg E b)) true.))) (host S) (test S fake id)" with
  | .ok c => c.results.forM IO.println
  | .error e => IO.println e.show

/- check says an admitted theorem's debt is admitted, and lists a law tested at its host through a
definition that owes even when the sketch states no theorem. -/
/--
info: ; not decided: t owes the cone over E, (edge a b false.): (= (seq id false.) (seq id true.)) : (-> (record) (variant (false (record)) (true (record)))); admitted without proof
; not decided: S.w owes the cone over E, (edge a b false.): (= (seq (tupling) false.) (seq (tupling) true.)) : (-> (record) (variant (false (record)) (true (record)))); not admitted until lawvere prove proves it
; not decided: the law fake of S at its host uses S.w, which owes equations; not admitted until lawvere prove admits that
-/
#guard_msgs in
#eval do
  match checkSource "(alias B (variant (false (record)) (true (record)))) (dia E (vertex a (record)) (vertex b B) (edge a b true.) (edge a b false.)) (theorem t (= (mediate (cone E (a (from (record) id)))) (mediate (cone E (a (from (record) id)))))) (admit t)" with
  | .ok c => c.owingLines.forM IO.println
  | .error e => IO.println e.show
  match checkSource "(alias B (variant (false (record)) (true (record)))) (sketch S (dia E (vertex a (record)) (vertex b B) (edge a b true.) (edge a b false.)) (def w (-> (record) (lim E)) (mediate (cone E (a (tupling))))) (law fake (-> (record) B) (= (seq w (leg E b)) true.))) (host S)" with
  | .ok c => c.owingLines.forM IO.println
  | .error e => IO.println e.show

end Lawvere.Lang.EvalTests
