import LawvereNext.Lang.Prove

/-!
# Tests of the forms of theorems and data types, and of the rules emitted from equations

Data types as functors of their parameters, object variables, the action on arrows, folds from
an algebra, the case analysis beside a context: what the checker and the evaluator print,
pinned. Then the rule that the emitter writes for an equation, pinned in the cases where its
form matters for soundness. The proofs themselves are tested by scripts/test-prove.sh, which
runs egglog. Lean's `#guard_msgs` is used here only, to run the tool and compare its output.
-/

namespace Lawvere.Lang.ProveTests

def check (src : String) : IO Unit := IO.println (report src)
def run (src : String) : IO Unit := IO.println (runSource src)

/-- The ends of every sub-expression of the body of a definition made at the top level. -/
def endsOf (defn : Name) (src : String) : IO Unit :=
  match checkSource src with
  | .ok c =>
    match (c.sketch? "").bind (·.defs.find? (·.name == defn)) with
    | some d => IO.println d.body.showAllEnds
    | none => IO.println "no such definition"
  | .error e => IO.println e.show

/-- The lines of the theory of a sketch that mention a name, with every definition admitted. -/
def theoryLines (home : Name) (name : String) (src : String) : IO Unit :=
  match checkSource src with
  | .ok c =>
    let defs := c.sketches.flatMap fun sk => sk.defs.map ((sk.name, ·.name))
    let lines := (c.theory home c.placed.length [] defs).filter fun l => (l.splitOn name).length > 1
    IO.println s!"{name} in the theory of {home}: {lines.length} lines, from {lines.head?.getD "none"}"
  | .error e => IO.println e.show

def list : String := "(data List (X) (variant (nil (record)) (cons (record (head X) (tail (List X))))))
"

def lists : String := list ++ "(data Nat () (variant (zero (record)) (succ Nat)))
"

def arith : String := list ++ "(sketch Arith
  (ob int)
  (ar zero (-> (record) int))
  (ar one (-> (record) int))
  (ar add (-> (record (l int) (r int)) int))
  (ar le (-> (record (l int) (r int)) (variant (false (record)) (true (record)))))
  (def succ (-> int int) (seq (tupling (l id) (r (seq (tupling) one))) add)))
(host Arith (ob int Int) (ar zero 0) (ar one 1) (ar add Int.add) (ar le Int.le))
"

/- A data type is a functor of its parameters; a definition lists its object variables. The checked form. -/
/--
info: (data List (X) (variant (cons (record (head X) (tail (List X)))) (nil (record))))
(data Nat () (variant (succ Nat) (zero (record))))
(over
  (def length (X) (-> (List X) Nat) (fold List (cons (seq .tail succ)) (nil zero)))
  (def single (X) (-> X (List X)) (seq (tupling (head id) (tail (seq (tupling) nil))) cons))
  (def twice (X) (-> X (List (List X))) (seq single single)))
-/
#guard_msgs in
#eval check (lists ++ "(def length (X) (-> (List X) Nat) (fold List (cases (nil zero) (cons (seq .tail succ)))))
(def single (X) (-> X (List X)) (seq (tupling (head id) (tail (seq (tupling) nil))) cons))
(def twice (X) (-> X (List (List X))) (seq single single))")

/- The ends of every sub-expression: a use of a definition is at an instance of its variables. -/
/--
info: (seq single single) : (-> X (List (List X)))
single : (-> X (List X))
single : (-> (List X) (List (List X)))
-/
#guard_msgs in
#eval endsOf "twice" (lists ++ "(def single (X) (-> X (List X)) (seq (tupling (head id) (tail (seq (tupling) nil))) cons))
(def twice (X) (-> X (List (List X))) (seq single single))")

/- The object variables of the definition being checked are rigid: X is not Y. -/
/--
info: 3:25: error in definition bad, at id:
  expected target: Y
  found target:    X
-/
#guard_msgs in
#eval check (lists ++ "(def bad (X Y) (-> X Y) id)")

/- A rigid variable is not solved by a use either: single at X does not give a list of Y. -/
/--
info: 4:32: error in definition bad, at single:
  expected target: (List Y)
  found target:    (List X)
-/
#guard_msgs in
#eval check (lists ++ "(def single (X) (-> X (List X)) (seq (tupling (head id) (tail (seq (tupling) nil))) cons))
(def bad (X Y) (-> X (List Y)) single)")

/- A name that is neither declared nor listed is an error. -/
/--
info: 3:12: error in definition f:
  unknown object X: not an object symbol or an alias of this sketch, a listed object variable, or a data type
-/
#guard_msgs in
#eval check (lists ++ "(def f (-> X X) id)")

/- A data type is given as many objects as it has parameters. -/
/--
info: 3:16: error in definition f:
  the data type List has 1 parameters, and is given 2
-/
#guard_msgs in
#eval check (lists ++ "(def f (X) (-> (List X X) Nat) id)")

/- The body of a data type is a variant. -/
/--
info: 1:1: error in data type Pair:
  the body of the data type Pair must be a variant: its alternatives are the constructors
-/
#guard_msgs in
#eval check ("(data Pair (X) (record (l X) (r X)))")

/- Recursion at changed parameters is not accepted. -/
/--
info: 1:1: error in data type Nest:
  the data type Nest may occur in its own body only at its parameters, as listed
-/
#guard_msgs in
#eval check ("(data Nest (X) (variant (one X) (more (Nest (record (l X) (r X))))))")

/- The action of a data type takes one arrow for each parameter. -/
/--
info: 3:35: error in definition f, at (map List id id):
  the data type List has 1 parameters, and is given 2
-/
#guard_msgs in
#eval check (lists ++ "(def f (X) (-> (List X) (List X)) (map List id id))")

/- A fold takes an algebra, from the body of the data type with the target in its place: any arrow, not only cases. -/
/--
info: (data List (X) (variant (cons (record (head X) (tail (List X)))) (nil (record))))
(data Nat () (variant (succ Nat) (zero (record))))
(over
  (def alg (-> (variant (cons (record (head Nat) (tail Nat))) (nil (record))) Nat) (cases (cons (seq .tail succ)) (nil zero)))
  (def count (-> (List Nat) Nat) (fold List (cons (seq cons. alg)) (nil (seq nil. alg)))))
-/
#guard_msgs in
#eval check (lists ++ "(def alg (-> (variant (nil (record)) (cons (record (head Nat) (tail Nat)))) Nat) (cases (nil zero) (cons (seq .tail succ))))
(def count (-> (List Nat) Nat) (fold List alg))")

/- An algebra of the wrong shape is reported at the fold's algebra. -/
/--
info: 3:43: error in definition bad, at (cases (nil zero)):
  a case has one leg for each alternative of its source
  source: (variant (cons (record (head X) (tail Nat))) (nil (record)))
  no leg at: cons
-/
#guard_msgs in
#eval check (lists ++ "(def bad (X) (-> (List X) Nat) (fold List (cases (nil zero))))")

/- A theorem lists its object variables; with none listed and none determined, an end is unknown. -/
/--
info: 3:1: error in theorem t, at (tupling (head id) (tail (seq (tupling) nil))):
  its source cannot be determined: give it, as (from A f)
-/
#guard_msgs in
#eval check (lists ++ "(theorem t (= (seq (tupling (head id) (tail (seq (tupling) nil))) cons (fold List (cases (nil nil) (cons cons)))) (seq (tupling (head id) (tail (seq (tupling) nil))) cons)))")

/- Values: map and fold over a data type of the file, in a hosted sketch. -/
/--
info: (cons (record (head 2) (tail (cons (record (head 3) (tail (nil (record))))))))
5
6
(cons (record (head 0) (tail (cons (record (head 0) (tail (nil (record))))))))
-/
#guard_msgs in
#eval run (arith ++ "(over Arith
  (def xs (-> (record) (List int)) (seq (tupling (head 1) (tail (seq (tupling (head 2) (tail (seq (tupling) nil))) cons))) cons))
  (def sum (-> (List int) int) (fold List (cases (nil zero) (cons (seq (tupling (l .head) (r .tail)) add)))))
  (def append (X) (-> (record (l (List X)) (r (List X))) (List X))
    (seq (tupling (1 .r) (2 .l)) (run (fold List (cases (nil ask) (cons cons))))))
  (def isZero (-> int (variant (false (record)) (true (record)))) (seq (tupling (l id) (r (seq (tupling) zero))) le))
  (def orZero (-> int int) (seq (tupling (1 id) (2 isZero)) (run (cases (true (seq ask succ)) (false (seq (tupling) zero)))))))
(eval Arith (seq xs (map List succ)))
(eval Arith (seq xs (map List succ) sum))
(eval Arith (seq (tupling (l xs) (r xs)) append sum))
(eval Arith (seq xs (map List orZero)))")

/-! ## Contexts -/

/- A run is printed as written: the checker translates nothing. -/
/--
info: (data List (X) (variant (cons (record (head X) (tail (List X)))) (nil (record))))
(over
  (def append (X) (-> (record (l (List X)) (r (List X))) (List X)) (seq (tupling (1 .r) (2 .l)) (run (fold List (cons cons) (nil ask))))))
-/
#guard_msgs in
#eval check (list ++ "(def append (X) (-> (record (l (List X)) (r (List X))) (List X))
  (seq (tupling (1 .r) (2 .l)) (run (fold List (cases (nil ask) (cons cons))))))")

/- The generic point of the empty context is the unit. -/
/--
info: 2:37: error in definition bad, at ask:
  expected target: (List X)
  found target:    (record)
-/
#guard_msgs in
#eval check (list ++ "(def bad (X) (-> (List X) (List X)) ask)")

/- A name of a context is used in that context only; sub reindexes it. -/
/--
info: 3:30: error in definition bad, at f:
  f is in the context X, and is used in the context (record)
  a name of another context is reindexed into this one by (sub u f)
-/
#guard_msgs in
#eval check (list ++ "(def f (X) (in X) (-> (record) X) ask)
(def bad (X) (-> (record) X) f)")

/- The ends of every sub-expression of a definition in a context. -/
/--
info: (seq (tupling (1 ask) (2 id)) (run ask)) : (-> (List X) X)
(tupling (1 ask) (2 id)) : (-> (List X) (tuple X (List X)))
ask : (-> (List X) X)
id : (-> (List X) (List X))
(run ask) : (-> (tuple X (List X)) X)
ask : (-> (List X) X)
-/
#guard_msgs in
#eval endsOf "g" (list ++ "(def g (X) (in X) (-> (List X) X) (seq (tupling (1 ask) (2 id)) (run ask)))")

/- Values: a run inside a run, handed the outer context in its pair; sub along a base arrow;
curry and ev. -/
/--
info: 11
15
8
-/
#guard_msgs in
#eval run (arith ++ "(over Arith
  (def addBoth (-> int int)
    (seq (tupling (1 id) (2 succ))
      (run (seq (tupling (1 (tupling (outer ask) (m id))) (2 id)) (run (seq (tupling (l (seq ask .outer)) (r (seq ask .m))) add))))))
  (def viaSub (-> int int)
    (seq (tupling (1 id) (2 id)) (run (sub (seq (tupling (l id) (r id)) add) (seq (tupling (l ask) (r id)) add)))))
  (def twice (-> int int) (seq (tupling (1 (curry (seq (tupling (l .2) (r .2)) add))) (2 id)) ev)))
(eval Arith (seq 5 addBoth))
(eval Arith (seq 5 viaSub))
(eval Arith (seq 4 twice))")

/-! ## Models, extensions, exponentials, chains -/

def preds : String := list ++ "(alias Bool (variant (false (record)) (true (record))))
(sketch Pred (ob X) (ar p (-> X Bool)))
(over Pred (def filter (-> (List X) (List X))
  (fold List (cases (nil nil)
    (cons (seq (tupling (1 id) (2 (seq .head p))) (run (cases (true (seq ask cons)) (false (seq ask .tail))))))))))
(extend Preds Pred (ar q (-> X Bool)))
"

/- An extension sees the definitions of the sketch it extends; a model written in place sends
the listed symbols to their images and the others to themselves; a chain has its steps. -/
/--
info: (data List (X) (variant (cons (record (head X) (tail (List X)))) (nil (record))))
(over
  (alias Bool (variant (false (record)) (true (record)))))
(sketch Pred
  (ob X)
  (ar p (-> X (variant (false (record)) (true (record)))))
  (def filter (-> (List X) (List X)) (fold List (cons (seq (tupling (1 id) (2 (seq .head p))) (run (cases (false (seq ask .tail)) (true (seq ask cons)))))) (nil nil))))
(extend Preds Pred
  (ar q (-> X (variant (false (record)) (true (record)))))
  (def qp (-> (List X) (List X)) (seq (at ((p q)) filter) filter))
  (theorem chain (-> (List X) (List X)) (= (seq (at ((p q)) filter) filter) qp (seq filter (at ((p q)) filter)))))
-/
#guard_msgs in
#eval check (preds ++ "(over Preds
  (def qp (-> (List X) (List X)) (seq (at ((p q)) filter) filter))
  (theorem chain (= (seq (at ((p q)) filter) filter) qp (seq filter (at ((p q)) filter)))))")

/- A binding of a model in place is a symbol of the definition's sketch. -/
/--
info: 8:45: error in definition bad of sketch Preds, at (at ((r q)) filter):
  r is not a symbol of Pred, the sketch the definition is over
-/
#guard_msgs in
#eval check (preds ++ "(over Preds (def bad (-> (List X) (List X)) (at ((r q)) filter)))")

/- The model in place reads the context of where it stands: filter at a predicate that reads
it is in that context. -/
/--
info: (seq (tupling (1 .1) (2 .2)) (run (at ((X X) (p (seq (tupling (l id) (r ask)) eqX))) filter))) : (-> (tuple X (List X)) (List X))
(tupling (1 .1) (2 .2)) : (-> (tuple X (List X)) (tuple X (List X)))
.1 : (-> (tuple X (List X)) X)
.2 : (-> (tuple X (List X)) (List X))
(run (at ((X X) (p (seq (tupling (l id) (r ask)) eqX))) filter)) : (-> (tuple X (List X)) (List X))
(at ((X X) (p (seq (tupling (l id) (r ask)) eqX))) filter) : (-> (List X) (List X))
filter : (-> (List X) (List X))
-/
#guard_msgs in
#eval match checkSource (preds ++ "(sketch Eq (ob X) (ar eqX (-> (record (l X) (r X)) Bool)))
(over Eq (def same (-> (tuple X (List X)) (List X))
  (seq (tupling (1 .1) (2 .2)) (run (at ((X X) (p (seq (tupling (l id) (r ask)) eqX))) filter)))))") with
  | .ok c => IO.println ((((c.sketch? "Eq").bind (·.defs.head?)).map fun (d : Def) => d.body.showAllEnds).getD "none")
  | .error e => IO.println e.show

/- An exponential: curry into it, ev out of it. -/
/--
info: (seq (tupling (1 (curry .2)) (2 id)) ev) : (-> (List X) (List X))
(tupling (1 (curry .2)) (2 id)) : (-> (List X) (tuple (=> (List X) (List X)) (List X)))
(curry .2) : (-> (List X) (=> (List X) (List X)))
.2 : (-> (tuple (List X) (List X)) (List X))
id : (-> (List X) (List X))
ev : (-> (tuple (=> (List X) (List X)) (List X)) (List X))
-/
#guard_msgs in
#eval endsOf "k" (list ++ "(def k (X) (-> (List X) (List X)) (seq (tupling (1 (curry .2)) (2 id)) ev))")

/- What the prototype refuses: a name of a context among several declarations; a
model in place of a sketch with laws, which would owe them; a parameter under an exponential,
a function kept in data. -/
/--
info: 3:100: error in definition bogus, at f:
  f has several declarations and one of them is in a context: give the others other names
-/
#guard_msgs in
#eval check (list ++ "(alias B (variant (false (record)) (true (record))))
(def f (in B) (-> (record) B) ask) (data Box () (variant (f (record)))) (def bogus (-> (record) B) f)")

/--
info: 5:26: error in definition bad, at (at ((bit false.)) get):
  OnlyYes has laws: a model of it is declared with model, which owes them
-/
#guard_msgs in
#eval check (list ++ "(alias B (variant (false (record)) (true (record))))
(sketch OnlyYes (ar bit (-> (record) B)) (law must-be-true (-> (record) B) (= bit true.)))
(over OnlyYes (def get (-> (record) B) bit))
(def bad (-> (record) B) (at ((bit false.)) get))")

/--
info: 3:1: error in data type Box:
  a parameter of the data type Box occurs under an exponential: functions kept in data are not in the prototype
-/
#guard_msgs in
#eval check (list ++ "(alias B (variant (false (record)) (true (record))))
(data Box (X) (variant (wrap (=> B X))))")

/-! ## Rules from equations -/

/-- The rule of an equation between arrows out of `src`, as text. -/
def rule (src l r : E) (tgt : E := .var "a__") : IO Unit := IO.println ((equationRule "t" src tgt l r).getD "no rule")

def listX : E := .app "T.List" [.var "x"]
def nil : E := .app "C.List.nil" [.var "x"]
def append : E := .app "D..append" [.var "x"]

/- The unit of append: the head is followed through the tupling, and an arrow into the unit on
the left is any arrow. -/
/--
info: (rule ((= t__ (App (D..append x) (Pair v (App (C.List.nil x) u0__)))) (Ty t__ g__ a__) (Ty u0__ g__ (One))) ((union t__ v)) :ruleset lemmas :name "t")
-/
#guard_msgs in
#eval rule listX (.app "Comp" [.pair (.idA listX) (.app "Comp" [.app "Bang" [listX], nil]), append]) (.idA listX)

/- The other way there is no rule: its left side would be a bare variable. -/
/--
info: no rule
-/
#guard_msgs in
#eval rule listX (.idA listX) (.app "Comp" [.pair (.idA listX) (.app "Comp" [.app "Bang" [listX], nil]), append])

/- An arrow into the unit on the right is the one from the source of the composite matched on
the left, t__: never from the source of some other arrow, which would equate arrows of two
sources. Here the head does not occur on the left at all: the rule asks for an arrow from the
stage into the source, since the statement says nothing where the source has no point. -/
/--
info: (rule ((= t__ (App (Tru) u0__)) (Ty t__ g__ a__) (Ty v g__ (T.List x)) (Pure v) (Ty u0__ g__ (One))) ((union t__ (App (Fls) (Bang g__)))) :ruleset lemmas :name "t")
-/
#guard_msgs in
#eval rule listX (.app "Comp" [.app "Bang" [listX], .app "Tru" []]) (.app "Comp" [.app "Bang" [listX], .app "Fls" []])

/- A component of the head on the right that the left side does not read gives no rule: the
rule would hold for every arrow from the stage into the component, of which its own right side
makes more. -/
/--
info: no rule
-/
#guard_msgs in
#eval rule (.prod listX listX) (.app "Comp" [.pair (.fst listX listX) (.app "Comp" [.app "Bang" [.prod listX listX], nil]), append])
  (.app "Comp" [.pair (.fst listX listX) (.snd listX listX), append])

/- A leaf of the head read only under a cone is typed by its component: the swap of two units is
not a rule for the swap of any pair. -/
/--
info: (rule ((= t__ (Pair vr vl)) (Ty t__ g__ a__) (Ty vl g__ (One)) (Ty vr g__ (One))) ((union t__ (Pair vl vr))) :ruleset lemmas :name "t")
-/
#guard_msgs in
#eval rule (.prod .one .one) (.pair (.snd .one .one) (.fst .one .one)) (.idA (.prod .one .one))

/- An owing definition of a sketch with laws is only its constructor outside its home theory, as
are the definitions whose ends reach it: what it owes was proved from laws a model need not
satisfy. A definition of a sketch with no law that uses an owing one is emitted everywhere. -/
def boom : String := "(alias Bool (variant (false (record)) (true (record))))
(dia E2 (vertex a (record)) (vertex b Bool) (edge a b true.) (edge a b false.))
(sketch Boom (law boom (-> (=> Bool Bool) Bool) (= (seq (tupling) true.) (seq (tupling) false.)))
  (def w (-> (=> Bool Bool) (lim E2)) (mediate (cone E2 (a (tupling)))))
  (dia K (vertex a (record)) (vertex b Bool) (edge a b (seq (curry .2) w (leg E2 b))))
  (def g (in (lim K)) (-> (record) (record)) id))
(sketch H)
(host H)
(over H (def h (-> (=> Bool Bool) (lim E2)) (mediate (cone E2 (a (tupling))))) (def uses-h (-> (=> Bool Bool) Bool) (seq h (leg E2 b))))
(sketch T)
"

/--
info: D.Boom.w in the theory of Boom: 7 lines, from (constructor D.Boom.w () Arr)
D.Boom.w in the theory of H: 1 lines, from (constructor D.Boom.w () Arr)
D.Boom.g in the theory of H: 1 lines, from (constructor D.Boom.g () Arr)
D.H.uses-h in the theory of T: 5 lines, from (constructor D.H.uses-h () Arr)
-/
#guard_msgs in
#eval do
  theoryLines "Boom" "D.Boom.w" boom
  theoryLines "H" "D.Boom.w" boom
  theoryLines "H" "D.Boom.g" boom
  theoryLines "T" "D.H.uses-h" boom

/- A law-dependent definition's typing and unfolding in its home theory are at its sketch's own
symbols, its object variables still variables; the typer refuses it at any other arguments. -/
def evil : String := "(alias B (variant (false (record)) (true (record))))
(dia E (vertex a (record)) (vertex b B) (edge a b true.) (edge a b false.))
(sketch Evil (ob X)
  (law empty (-> X B) (= (seq (tupling) true.) (seq (tupling) false.)))
  (def w (a) (-> (record (l X) (r a)) (lim E)) (mediate (cone E (a (tupling))))))
"

/--
info: (rule ((= f (D.Evil.w x-a (O.Evil.X)))) ((Ty f (Prod (O.Evil.X) x-a) (Lim (Dia.2.0-1.0-1 (One) (Bool) (Tru) (Fls))))) :ruleset typing :name "ty-D.Evil.w")
(rewrite (App (D.Evil.w x-a (O.Evil.X)) v) (App (Med.2.0-1.0-1 (Dia.2.0-1.0-1 (One) (Bool) (Tru) (Fls)) (Bang (Prod (O.Evil.X) x-a)) (Comp (Bang (Prod (O.Evil.X) x-a)) (Tru))) v) :ruleset ev :name "def-D.Evil.w")
at its home: (Prod (O.Evil.X) (Bool)) to (Lim (Dia.2.0-1.0-1 (One) (Bool) (Tru) (Fls)))
elsewhere: D.Evil.w holds only at the symbols of its sketch, here at (Bool) for (O.Evil.X), in (D.Evil.w (Bool) (Bool))
-/
#guard_msgs in
#eval do
  match checkSource evil with
  | .error e => IO.println e.show
  | .ok c =>
    let defs := c.sketches.flatMap fun (sk : Sketch) => sk.defs.map fun (d : Def) => (sk.name, d.name)
    let lines := (c.theory "Evil" c.placed.length [] defs).filter fun (l : String) =>
      (l.splitOn "ty-D.Evil.w").length > 1 || (l.splitOn "def-D.Evil.w").length > 1
    lines.forM IO.println
    let typed (e : E) : String := match e.typeIn c.sigs [] with
      | .ok (a, b) => s!"{a.show} to {b.show}"
      | .error why => why
    IO.println s!"at its home: {typed (.app "D.Evil.w" [.bool, .app "O.Evil.X" []])}"
    IO.println s!"elsewhere: {typed (.app "D.Evil.w" [.bool, .bool])}"

/- An in-place application is a reference made where it is written: the instance is visited in
the caller's sketch, the definition it names in its home. -/
/--
info: in-place instance X: site=H
definition poly: site=F
-/
#guard_msgs in
#eval do
  match checkSource "(sketch F (ob X) (def poly (a) (-> a a) id))
(sketch H (ob X))
(over H (theorem ambient-id (-> X X) (= (at ((X (record))) F.poly) id)))" with
  | .error e => IO.println e.show
  | .ok c =>
    let some th := (c.sketch? "H").bind (·.theorems.head?) | IO.println "no theorem"
    let root : Site := ⟨"H", .tm th.law.lhs⟩
    let some (_, g) := (root.children c).find? (fun (x : Via × Site) => x.1 == Via.inner) | IO.println "no inner site"
    (g.children c).forM fun (v, s) => match v, s.part with
      | .carried, .ty a => IO.println s!"in-place instance {a.show}: site={s.sk}"
      | .named, .defn d => IO.println s!"definition {d.name}: site={s.sk}"
      | _, _ => pure ()

/- A constant's ends at its arguments are typed too: a diagram there must have its edges between
its vertices at that instance (dia-in-constant-type-unchecked). The signature is made by hand: an
edge typed at the unit between vertices at the object variable. -/
/--
info: at the unit: (Lim (Dia.2.0-1 (One) (One) (Id (One)))) to (One)
at the booleans: an edge of 2.0-1, in (D.T.k (Bool)): (One) is not (Bool)
-/
#guard_msgs in
#eval do
  let d : DShape := ⟨2, [(0, 1)]⟩
  let x := E.var "o-X"
  let sigs : List (String × Sig) := [(d.dia, .dia d),
    ("D.T.k", .arrow ["o-X"] [] (.app "Lim" [.app d.dia [x, x, .idA .one]]) x)]
  let typed (e : E) : String := match e.typeIn sigs [] with
    | .ok (a, b) => s!"{a.show} to {b.show}"
    | .error why => why
  IO.println s!"at the unit: {typed (.app "D.T.k" [.one])}"
  IO.println s!"at the booleans: {typed (.app "D.T.k" [.bool])}"

/- The prelude's rules are typed as the recipe's are, in every theory: every one of them types. -/
/--
info: 87 rules and 39 rewrites, every one typed
-/
#guard_msgs in
#eval do
  let forms := (topForms prelude).filter fun (l : String) => (ruleHead? l).isSome
  let rules := (forms.filter fun (l : String) => ruleHead? l == some "rule").length
  match forms.filterMap fun l => (checkRuleLine [] l).map (s!"{l}: {·}") with
  | [] => IO.println s!"{rules} rules and {forms.length - rules} rewrites, every one typed"
  | bad => bad.forM IO.println

/- A rule is read by its head as egglog reads it, whatever space follows (prelude-head-whitespace);
an object too deep to type is refused, not accepted (deep-end-accepted). -/
/--
info: [; not emitted: an ill-typed rule (a union: (One) is not (Bool)): (rewrite   (Id (One)) (Tru))]
[; not emitted: an ill-typed rule (a union: (One) is not (Bool)): (   rewrite (Id (One)) (Tru))]
an object nested too deep to be typed, in (D.T.k (Bool))
an edge of 2.0-1, in (D.T.a (Id (Bool))): (Bool) is not (One)
-/
#guard_msgs in
#eval do
  IO.println (typedLines [] (topForms "(rewrite\n  (Id (One)) (Tru))"))
  IO.println (typedLines [] (topForms "(\n  rewrite (Id (One)) (Tru))"))
  let d : DShape := ⟨2, [(0, 1)]⟩
  let x := E.var "o-X"
  let deep := (List.range 65).foldl (fun (o : E) _ => .prod o .one) (.app "Lim" [.app d.dia [x, x, .idA .one]])
  let sigs : List (String × Sig) := [(d.dia, .dia d), ("D.T.k", .arrow ["o-X"] [] deep x)]
  match (E.app "D.T.k" [.bool]).typeIn sigs [] with
  | .ok _ => IO.println "accepted"
  | .error why => IO.println why
  -- at an arrow argument alone, the ends are typed too
  let sigsA : List (String × Sig) := [(d.dia, .dia d), ("D.T.a", .arrow [] [("s-f", .bool, .bool)] (.app "Lim" [.app d.dia [.one, .one, .var "s-f"]]) .one)]
  match (E.app "D.T.a" [.idA .bool]).typeIn sigsA [] with
  | .ok _ => IO.println "accepted"
  | .error why => IO.println why

end Lawvere.Lang.ProveTests
