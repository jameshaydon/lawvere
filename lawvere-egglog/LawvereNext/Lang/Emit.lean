import LawvereNext.Lang.Eval
import LawvereNext.Lang.Prelude

/-!
# Emission: the checked program as an egglog theory

The prover's terms are arrows with their sources, as in the prelude. A checked program becomes
that prelude followed, for each declaration in the order of the file, by what a fixed recipe
gives it:

- an object symbol: a constant object; an arrow symbol: a constant arrow with its type;
- a data type: its object, its constructors, its fold with the computation rule at each
  constructor, the fold in a context, the uncurried fold into an exponential, its action on
  arrows, and the comparison of two arrows out of it after its constructors;
- a definition: a constant arrow with its type and its unfolding; for a definition that is a
  fold, the fold's computation rules instead;
- a law, and a theorem once proved or admitted: a rule on composites from a head;
- the theorem to prove: its two sides, asked, and the fixed schedule; and, for induction, one
  step at a time over a generated sketch.

An arrow in a context E from A is emitted as the base arrow from the pair of E and A, by the
laws of `run`; the laws that need a head (a fold, a map or a case analysis in a context, a
definition at a model in a context) are constructors whose rule fires only at a pair of a
context and a value. An arrow into an exponential is emitted uncurried. Nothing here depends on
the statement being proved.
-/

namespace Lawvere.Lang

/-! ## egglog terms -/

/-- A term, a fact or an action of egglog. -/
inductive E where
  | app (f : String) (args : List E)
  | var (x : String)
deriving Inhabited, BEq

partial def E.show : E → String
  | .var x => x
  | .app f args => "(" ++ " ".intercalate (f :: args.map E.show) ++ ")"

partial def E.vars : E → List String
  | .var x => [x]
  | .app _ args => args.flatMap E.vars

/-- Every sub-term replaced by its image, innermost first. -/
partial def E.rewrite (h : E → E) : E → E
  | .var x => h (.var x)
  | .app f args => h (.app f (args.map (E.rewrite h)))

namespace E

def one : E := .app "One" []
def bool : E := .app "Bool" []
def prod (a b : E) : E := .app "Prod" [a, b]
def sum (a b : E) : E := .app "Sum" [a, b]
def idA (a : E) : E := .app "Id" [a]
def pair (f g : E) : E := .app "Pair" [f, g]
def fst (a b : E) : E := .app "Fst" [a, b]
def snd (a b : E) : E := .app "Snd" [a, b]
def ap (f x : E) : E := .app "App" [f, x]
def ev (f x : E) : E := .app "Ev" [f, x]
def ty (f a b : E) : E := .app "Ty" [f, a, b]
def eq (a b : E) : E := .app "=" [a, b]
def union (a b : E) : E := .app "union" [a, b]
def pure (f : E) : E := .app "Pure" [f]
def wk (f : E) : E := .app "Wk" [.var "p", f]
def exp (a b : E) : E := .app "Exp" [a, b]
def curry (f : E) : E := .app "Curry" [f]
def apply (a b : E) : E := .app "Apply" [a, b]
def atE (f e : E) : E := .app "At" [f, e]

/-- f then g, an identity dropped. -/
def comp (f g : E) : E :=
  match f, g with
  | .app "Id" _, _ => g
  | _, .app "Id" _ => f
  | _, _ => .app "Comp" [f, g]

end E

/-- The arrow with the laws that shorten it applied statically, innermost first: identities
dropped, a cone followed by a projection is its leg, the cone of the two projections is the
identity, and evaluation after a curried arrow beside the argument is the uncurried arrow. -/
partial def E.norm : E → E
  | .app f args =>
    let args := args.map E.norm
    match f, args with
    | "Comp", [.app "Id" _, g] | "Comp", [g, .app "Id" _] => g
    | "Comp", [.app "Pair" [u, _], .app "Fst" _] => u
    | "Comp", [.app "Pair" [_, v], .app "Snd" _] => v
    | "Comp", [.app "Pair" [.app "Comp" [.app "Fst" [a, p], .app "Curry" [h]], .app "Snd" [a', p']], .app "Apply" _] =>
      if a == a' && p == p' then h else .app f args
    | "Pair", [.app "Fst" [a, b], .app "Snd" [a', b']] =>
      if a == a' && b == b' then .app "Id" [.app "Prod" [a, b]] else .app f args
    | _, _ => .app f args
  | e => e

/-- The record of the parts, in order: nested to the right, the unit for none. -/
def prodE : List E → E
  | [] => .one
  | [a] => a
  | a :: rest => .prod a (prodE rest)

/-- The variant of the parts, in order: nested to the right. -/
def sumE : List E → E
  | [] => .app "Zero" []
  | [a] => a
  | a :: rest => .sum a (sumE rest)

/-- The projection of the record of the parts at the i-th. -/
def projE : List E → Nat → E
  | [], _ => .idA .one
  | [a], _ => .idA a
  | a :: rest, 0 => .fst a (prodE rest)
  | a :: rest, i + 1 => .comp (.snd a (prodE rest)) (projE rest i)

/-- The injection into the variant of the parts at the i-th. -/
def injE : List E → Nat → E
  | [], _ => .idA .one
  | [a], _ => .idA a
  | a :: rest, 0 => .app "Inl" [a, sumE rest]
  | a :: rest, i + 1 => .comp (injE rest i) (.app "Inr" [a, sumE rest])

/-- The mediating arrow of a cone from src, its legs in the order of the record. -/
def coneE (src : E) : List E → E
  | [] => .app "Bang" [src]
  | [f] => f
  | f :: fs => .pair f (coneE src fs)

def caseE : List E → E
  | [] => .app "Absurd" []
  | [f] => f
  | f :: fs => .app "Case" [f, caseE fs]

/-! ## Commands -/

def quoted (s : String) : String := "\"" ++ s ++ "\""

def ruleCmd (name ruleset : String) (premises actions : List E) : String :=
  s!"(rule ({" ".intercalate (premises.map E.show)}) ({" ".intercalate (actions.map E.show)}) :ruleset {ruleset} :name {quoted name})"

def rewriteCmd (name : String) (l r : E) (subsume : Bool := false) : String :=
  s!"(rewrite {l.show} {r.show}{if subsume then " :subsume" else ""} :ruleset ev :name {quoted name})"

def constructorCmd (name : String) (args : List String) (sort : String := "Arr") : String :=
  s!"(constructor {name} ({" ".intercalate args}) {sort})"

/-- An identifier of egglog from a name of the program: a character egglog does not take in a
name, the underscore, and the dot that separates the parts of an identifier, written by its code
between underscores, so that distinct names stay distinct. -/
def mangle (s : String) : String :=
  String.join (s.toList.map fun c =>
    if c.isAlphanum || c == '-' then c.toString else s!"_{c.toNat}_")

/-- What every arrow constructor has: its declaration, that it is the same at every stage, that
it is of the base when its arrow arguments are, and its type; at its object and arrow variables,
then `fixed`, arguments of the base matched as given, each with its sort. -/
def arrowCmds (name : String) (obs : List String) (ars : List String) (src tgt : E) (fixed : List (E × String) := []) :
    List String :=
  let t := E.app name (obs.map .var ++ ars.map .var ++ fixed.map (·.1))
  let f := E.var "f"
  [constructorCmd name (obs.map (fun _ => "Ob") ++ ars.map (fun _ => "Arr") ++ fixed.map (·.2)),
   -- Seen at another stage the arrow is at its arguments seen there; but when its ends hold a
   -- diagram over its arguments, only arguments of the base leave it unchanged.
   if (src.vars ++ tgt.vars).any ars.contains then
     ruleCmd s!"wk-{name}" "ev" (.eq (.var "w") (.wk t) :: ars.map fun a => .pure (.var a)) [.union (.var "w") t]
   else rewriteCmd s!"wk-{name}" (.wk t) (.app name (obs.map .var ++ ars.map (fun a => .wk (.var a)) ++ fixed.map (·.1))),
   ruleCmd s!"pure-{name}" "typing" (.eq f t :: ars.map fun a => .pure (.var a)) [.pure f],
   ruleCmd s!"ty-{name}" "typing" [.eq f t] [.ty f src tgt]]

/-! ## Data types -/
/-! ## Data types -/

/-- The domain of a constructor, as far as the recipe reads it: a record's fields, in order;
where the data type itself occurs; a parameter; another data type at objects among which the
data type occurs, whose action carries the recursion; anything else. -/
inductive Shape where
  | unit
  | self
  | par (i : Nat)
  | other (a : E)
  | under (t : String) (args : List Shape)
  | pair (l r : Shape)
deriving Inhabited

/-- How the arrows of the recipe act on a domain: at the data type itself, the arrow `rec` from
`recSrc` to `recTgt`; at a parameter, its arrow and ends if it has one. -/
structure Action where
  recA : E
  recSrc : E
  recTgt : E
  par : Nat → Option (E × E × E)

namespace Shape

/-- The object, with recOb where the data type occurs and pars for its parameters. -/
partial def ob (recOb : E) (pars : List E) : Shape → E
  | .unit => .one
  | .self => recOb
  | .par i => pars.getD i .one
  | .other a => a
  | .under t args => .app ("T." ++ t) (args.map (ob recOb pars))
  | .pair l r => .prod (l.ob recOb pars) (r.ob recOb pars)

/-- An arrow into the object as a cone of the leaves, each named by its path. -/
partial def patWith (leaf : String → E) (pre : String) : Shape → E
  | .pair l r => .pair (l.patWith leaf (pre ++ "l")) (r.patWith leaf (pre ++ "r"))
  | _ => leaf pre

def pat (pre : String) (s : Shape) : E := s.patWith .var pre

/-- The leaves of the domain, each with its path and its object, and whether it is the data
type itself. -/
partial def leaves (recOb : E) (pars : List E) (pre : String) : Shape → List (String × E × Bool)
  | .pair l r => l.leaves recOb pars (pre ++ "l") ++ r.leaves recOb pars (pre ++ "r")
  | .unit => [(pre, .one, false)]
  | s@(.self) => [(pre, s.ob recOb pars, true)]
  | s => [(pre, s.ob recOb pars, false)]

/-- The ends and the arrow of the action at a leaf. -/
partial def acting (a : Action) (pars : List E) : Shape → E × E × E
  | .self => (a.recSrc, a.recTgt, a.recA)
  | .par i => (a.par i).getD (pars.getD i .one, pars.getD i .one, .idA (pars.getD i .one))
  | s@(.under t args) =>
    let parts := args.map (acting a pars)
    (s.ob a.recSrc pars, .app ("T." ++ t) (parts.map (·.2.1)),
      .app ("Map." ++ t) (parts.map (·.1) ++ parts.map (·.2.1) ++ parts.map (·.2.2)))
  | .pair l r =>
    let ((x, x', f), (y, y', g)) := (acting a pars l, acting a pars r)
    (.prod x y, .prod x' y', .pair (.app "Comp" [.fst x y, f]) (.app "Comp" [.snd x y, g]))
  | s => let o := s.ob a.recSrc pars; (o, o, .idA o)

/-- The cone of the leaves with the action applied at each leaf it moves. -/
partial def mapPat (a : Action) (pars : List E) (pre : String) : Shape → E
  | .pair l r => .pair (l.mapPat a pars (pre ++ "l")) (r.mapPat a pars (pre ++ "r"))
  | .unit | .other _ => .var pre
  | s@(.par i) => if (a.par i).isSome then .ap (s.acting a pars).2.2 (.var pre) else .var pre
  | s => .ap (s.acting a pars).2.2 (.var pre)

end Shape

/-- A data type as the recipe reads it: its name in egglog, its object parameters as variables,
and its constructors with their domains. -/
structure EData where
  name : String
  params : List String
  ctors : List (Name × Shape)

namespace EData

def pars (d : EData) : List E := d.params.map .var
def obAt (d : EData) (pars : List E) : E := .app ("T." ++ d.name) pars
def ob (d : EData) : E := d.obAt d.pars
def ctorName (d : EData) (c : Name) : String := s!"C.{d.name}.{mangle c}"
def ctorAt (d : EData) (pars : List E) (c : Name) : E := .app (d.ctorName c) pars
def ctor (d : EData) (c : Name) : E := d.ctorAt d.pars c
def legs (d : EData) : List String := d.ctors.map fun (c, _) => "g-" ++ mangle c
def foldName (d : EData) : String := "Fold." ++ d.name
def foldCName (d : EData) : String := "FoldC." ++ d.name
def ufoldName (d : EData) : String := "UFold." ++ d.name
def mapName (d : EData) : String := "Map." ++ d.name
def mapCName (d : EData) : String := "MapC." ++ d.name

/-- The fold with these legs into r, at an instance of the parameters. -/
def foldAt (d : EData) (pars : List E) (r : E) (legs : List E) : E := .app d.foldName (pars ++ r :: legs)

/-- The computation rules of an arrow that is the fold with the given legs out of the data type
at pars: after a constructor, the leg, with the arrow itself applied where the data type
occurs. -/
def foldRules (d : EData) (name : String) (pars : List E) (fold r : E) (legs : List E) : List String :=
  let act : Action := ⟨fold, d.obAt pars, r, fun _ => none⟩
  (d.ctors.zip legs).map fun ((c, s), g) =>
    rewriteCmd s!"{name}-{mangle c}" (.ap fold (.ap (d.ctorAt pars c) (s.pat "v")))
      (.ap g (s.mapPat act pars "v"))
      (subsume := match s with | .unit => true | _ => false)

/-- The same for the uncurried fold into the exponential from p to b: after a constructor and
beside the argument q, the uncurried leg, handed the curried fold at each sub-term. -/
def ufoldRules (d : EData) (name : String) (pars : List E) (ufold p b : E) (legs : List E) : List String :=
  let act : Action := ⟨.curry ufold, d.obAt pars, .exp p b, fun _ => none⟩
  (d.ctors.zip legs).map fun ((c, s), g) =>
    rewriteCmd s!"{name}-{mangle c}" (.ap ufold (.pair (.ap (d.ctorAt pars c) (s.pat "v")) (.var "q")))
      (.ap g (.pair (s.mapPat act pars "v") (.var "q")))

/-- The action on arrows is stated when no constructor has, beside the parameters and the data
type itself, an object in which a parameter occurs. -/
partial def hasMap (d : EData) : Bool :=
  !d.params.isEmpty && d.ctors.all fun (_, s) => closed s
where
  closed : Shape → Bool
    | .other a => a.vars.isEmpty
    | .pair l r => closed l && closed r
    | .under _ args => args.all closed
    | _ => true

/-- The action of the data type on arrows, one for each parameter: after a constructor, the
constructor of the arrows' targets, with each arrow applied at its parameter and the action
itself where the data type occurs; that it preserves composites and identities, with a map of
a map of a value that is that value not matched again; the action in a context, at a pair of a
context and a value; and two actions over one value compared at the generic element of the
stage, each arrow seen there. -/
def mapCmds (d : EData) : List String :=
  let tag (suffix : String) := d.params.map fun x => x ++ suffix
  let (xs, ys, zs) := ((tag "1").map E.var, (tag "2").map E.var, (tag "3").map E.var)
  let hs := tag "-h"
  let ks := tag "-k"
  let map (xs ys fs : List E) : E := .app d.mapName (xs ++ ys ++ fs)
  let m := map xs ys (hs.map .var)
  let v := E.var "v"
  let act : Action := ⟨m, d.obAt xs, d.obAt ys, fun i => some (xs.getD i .one, ys.getD i .one, .var (hs.getD i ""))⟩
  let c := E.var "c"
  let mapC := E.app d.mapCName (xs ++ ys ++ c :: hs.map .var)
  let arg :=
    match d.params with
    | [_] =>
      let (k1, k2, x, y, g, lx) := (E.var "k1", E.var "k2", xs.headD .one, ys.headD .one, E.var "g", E.var "lx")
      let (t1, t2) := (E.var "t1", E.var "t2")
      let at_ (k : E) : E := .ev (.app "Wk" [.fst g x, k]) (.snd g x)
      let premises := [.eq t1 (.ap (map [x] [y] [k1]) v), .eq t2 (.ap (map [x] [y] [k2]) v), .ty v g lx]
      [ruleCmd s!"{d.mapName}-arg-demand" "goal" premises [at_ k1, at_ k2, .app "Var" [.idA (.prod g x)]],
       ruleCmd s!"{d.mapName}-arg-ext" "goal" (premises ++ [.eq (at_ k1) (at_ k2)]) [.union t1 t2]]
    | _ => []
  arrowCmds d.mapName (tag "1" ++ tag "2") hs (d.obAt xs) (d.obAt ys)
    ++ d.ctors.map (fun (k, s) =>
        rewriteCmd s!"{d.mapName}-{mangle k}" (.ap m (.ap (d.ctorAt xs k) (s.pat "v")))
          (.ap (d.ctorAt ys k) (s.mapPat act xs "v"))
          (subsume := match s with | .unit => true | _ => false))
    ++ [rewriteCmd s!"{d.mapName}-comp" (.ap (map ys zs (ks.map .var)) (.ap m v))
          (.ap (map xs zs ((hs.zip ks).map fun (h, k) => .app "Comp" [.var h, .var k])) v),
        rewriteCmd s!"{d.mapName}-id" (.ap (map xs xs (xs.map .idA)) v) v,
        -- A value that is a map of a map of itself (as after a lemma map g ∘ map f = id) is
        -- not matched again through either map, as a fixed point is not: map composition
        -- would go round the cycle, making a new composite each time.
        let (there, back) := (map xs ys (hs.map .var), map ys xs (ks.map .var))
        ruleCmd s!"{d.mapName}-cycle" "fixp" [.eq c (.ap there (.var "d")), .eq (.var "d") (.ap back c)]
          [.app "subsume" [.ap there (.var "d")], .app "subsume" [.ap back c]]]
    ++ arrowCmds d.mapCName (tag "1" ++ tag "2" ++ ["c"]) hs (.prod c (d.obAt xs)) (d.obAt ys)
    ++ [rewriteCmd s!"run-{d.mapName}" (.ap mapC (.pair (.var "env") v))
          (.ap (map xs ys (hs.map fun h => .atE (.var h) (.var "env"))) v)]
    ++ arg

/-- The constructors after which two arrows out of the data type are compared. -/
def coverRules (d : EData) : List String :=
  let n := d.name
  let cs := d.ctors.map (·.1)
  let k (c : Name) := E.var ("k-" ++ mangle c)
  let g (c : Name) := E.var ("g-" ++ mangle c)
  let cov (s : E) (ks : List E) : E := .app ("Cov." ++ n) (s :: ks)
  let (a, b, l, r, s) := (E.var "a", E.var "b", E.var "l", E.var "r", E.var "s")
  let beside (side : String) (inner : E) (mk : E → E → E) : String :=
    ruleCmd s!"cov-{n}-{side}" "typing"
      (.app "NeedCov" [.prod a b] :: cov inner (cs.map k) :: cs.map fun c => .ty (k c) (g c) inner)
      [cov (.prod a b) (cs.map fun c => mk (k c) (g c))]
  let goal := [E.app "Goal" [l, r], .ty l s (.var "c"), cov s (cs.map k)]
  let sources := cs.map fun c => .ty (k c) (g c) s
  let head (c : Name) := E.ap (k c) (.idA (g c))
  let agree (c : Name) := E.eq (.ev l (head c)) (.ev r (head c))
  [s!"(relation Cov.{n} ({" ".intercalate ("Ob" :: cs.map fun _ => "Arr")}))",
   ruleCmd s!"cov-{n}" "typing" [.app "NeedCov" [d.ob]] [cov d.ob (cs.map d.ctor)],
   beside "left" a fun i gi => .pair (.app "Comp" [.fst gi b, i]) (.snd gi b),
   beside "right" b fun i gi => .pair (.fst a gi) (.app "Comp" [.snd a gi, i]),
   ruleCmd s!"cases-{n}-demand" "goal" (goal ++ sources)
     (cs.flatMap fun c => [.ev l (head c), .ev r (head c), .app "Var" [.idA (g c)]]),
   ruleCmd s!"cases-{n}" "goal" (goal ++ sources ++ cs.map agree) [.union l r]]

/-- The object of a data type, a constructor of egglog: declared before every symbol, since a
symbol's type may be at a data type. -/
def obCmd (d : EData) : String := constructorCmd ("T." ++ d.name) (d.params.map fun _ => "Ob") "Ob"

/-- Everything the recipe gives a data type after its object: its constructors; its fold, the fold in
a context (at a pair of a context and a value, the fold of the legs at the context) and the
uncurried fold into an exponential, each with its computation rules; its action on arrows; the
comparison after its constructors. -/
def cmds (d : EData) : List String :=
  let (r, c, p, b) := (E.var "r", E.var "c", E.var "xp", E.var "xb")
  let legs := d.legs.map E.var
  let foldC := E.app d.foldCName (d.pars ++ c :: r :: legs)
  let ufold := E.app d.ufoldName (d.pars ++ p :: b :: legs)
  d.ctors.flatMap (fun (k, s) => arrowCmds (d.ctorName k) d.params [] (s.ob d.ob d.pars) d.ob)
    ++ arrowCmds d.foldName (d.params ++ ["r"]) d.legs d.ob r
    ++ d.foldRules d.foldName d.pars (d.foldAt d.pars r legs) r legs
    ++ arrowCmds d.foldCName (d.params ++ ["c", "r"]) d.legs (.prod c d.ob) r
    ++ [rewriteCmd s!"run-{d.foldName}" (.ap foldC (.pair (.var "env") (.var "v")))
          (.ap (d.foldAt d.pars r (legs.map fun g => .atE g (.var "env"))) (.var "v"))]
    ++ arrowCmds d.ufoldName (d.params ++ ["xp", "xb"]) d.legs (.prod d.ob p) b
    ++ d.ufoldRules d.ufoldName d.pars ufold p b legs
    ++ (if d.hasMap then d.mapCmds else [])
    ++ d.coverRules

end EData

/-! ## Rules from equations -/

/-- The arrow f after the head: composites, cones, projections and evaluation at a curried
arrow are followed, as the prelude's rules would; an arrow into the unit is the placeholder
(Bang g__). -/
partial def applyTo (f head : E) : E :=
  match f, head with
  | .app "Id" _, _ => head
  | .app "Comp" [f, g], _ => applyTo g (applyTo f head)
  | .app "Pair" [f, g], _ => .pair (applyTo f head) (applyTo g head)
  | .app "Fst" _, .app "Pair" [u, _] => u
  | .app "Snd" _, .app "Pair" [_, v] => v
  | .app "Bang" _, _ => .app "Bang" [.var "g__"]
  | .app "Apply" _, .app "Pair" [.app "App" [.app "Curry" [g], h], x] => applyTo g (.pair h x)
  | _, _ => .ap f head

/-- A head into the object: a cone of variables for a record. -/
def headPat (pre : String) : E → E
  | .app "Prod" [a, b] => .pair (headPat (pre ++ "l") a) (headPat (pre ++ "r") b)
  | _ => .var pre

/-- Number the placeholders of arrows into the unit: in a pattern each is any arrow. -/
partial def numberUnits (e : E) : StateM Nat E :=
  match e with
  | .app "Bang" [.var "g__"] => do
    let i ← get
    set (i + 1)
    pure (.var s!"u{i}__")
  | .app f args => .app f <$> args.mapM numberUnits
  | e => pure e

/-- The equation l = r between arrows out of src, as a rule from l to r on composites from a
head, under the premises given; none if r has a variable that l does not match. An arrow into
the unit on the right is the one from the source of the composite matched on the left: the two
sides are arrows of one source. (Taking the source of any other arrow there would equate arrows
of different sources, which is how a statement true at one stage is used at another.) -/
def equationRule (name : String) (src tgt l r : E) (symbols : List E := []) (ruleset : String := "lemmas")
    (model : List E := []) : Option String :=
  let head := headPat "v" src
  let (lhs, units) := (numberUnits (applyTo l head)).run 0
  let rhs := applyTo r head
  -- Each arrow into the unit on the left is any arrow from the stage into the unit.
  let unitTypes := (List.range units).map fun i => E.ty (.var s!"u{i}__") (.var "g__") .one
  -- A leaf of the head that the left side reads only bare, under cones, or not at all, is not
  -- typed by matching: it is asked to be an arrow from the stage into its component. (Untyped,
  -- a statement true at one type is used at every type; and dropped, a component with no point
  -- at the stage is assumed to have one.) A unit component not read always has a point.
  let typed := underApp lhs
  let untyped := (headLeaves "v" src).filter fun (x, o) =>
    !typed.contains x && (lhs.vars.contains x || o != .one)
  -- A component the left side does not mention must have an arrow into it from the stage that
  -- is an arrow of the base (an arrow at another stage, under At, is no witness).
  let leafTypes := untyped.flatMap (fun (x, o) =>
      E.ty (.var x) (.var "g__") o :: if lhs.vars.contains x then [] else [.pure (.var x)]) ++ unitTypes
  -- The typing of each arrow symbol of a free sketch: the arrow matched, or, where the left side
  -- as matched does not mention it, a base arrow of its type, so that a model is there.
  -- A symbol in a diagram's edge, or tested by a split, is asked to be an arrow of the base: a
  -- diagram whose edge is at a stage has no limit the rules know.
  let inDiagrams := underDiagrams lhs ++ underDiagrams rhs
  -- At a model matched whole (`model`, its symbols bound by the match), the symbols need nothing more.
  let premises := model ++ symbols.flatMap fun
    | t@(.app _ (.var s :: _)) =>
      if lhs.vars.contains s && !inDiagrams.contains s then [t] else [t, .pure (.var s)]
    | _ => []
  let needsStage := rhs.vars.contains "g__" || !leafTypes.isEmpty
  -- A symbol or a component of the head that the right side has and the left side does not
  -- match would make a rule for every arrow of its type, which grows without end where its
  -- right side makes more of them: no rule. For a symbol that is the check below; for a
  -- component, its witness premises do not count as matching it in 'bound'.
  let rhsOnly := symbols.any fun
    | .app _ (.var s :: _) => rhs.vars.contains s && !lhs.vars.contains s
    | _ => false
  let bound := lhs.vars ++ premises.flatMap E.vars ++ if needsStage then ["g__"] else []
  match lhs with
  | .var _ => none
  | _ =>
    if rhs.vars.all bound.contains && !rhsOnly then
      some (ruleCmd name ruleset
        (.eq (.var "t__") lhs :: premises
          ++ (if needsStage then [.ty (.var "t__") (.var "g__") tgt] else []) ++ leafTypes)
        [.union (.var "t__") rhs])
    else none
where
  /-- The variables of the head into the object, each with its component. -/
  headLeaves (pre : String) : E → List (String × E)
    | .app "Prod" [a, b] => headLeaves (pre ++ "l") a ++ headLeaves (pre ++ "r") b
    | o => [(pre, o)]
  /-- The variables inside a diagram or a split. -/
  underDiagrams : E → List String
    | e@(.app f args) => if f.startsWith "Dia." || f == "Split" then e.vars else args.flatMap underDiagrams
    | .var _ => []
  /-- The variables that occur in the head of an application: typed by the arrow applied. -/
  underApp : E → List String
    | .app "App" [f, x] => underApp f ++ x.vars
    | .app _ args => args.flatMap underApp
    | .var _ => []

/-! ## The program -/

def isBool : Ty → Bool
  | .row .variant [("false", .row .record []), ("true", .row .record [])] => true
  | _ => false

def obName (sk : Name) (o : Name) : String := s!"O.{mangle sk}.{mangle o}"
/-- The constructor of the models of a sketch, at the images of its symbols. -/
def modelName (sk : Name) : String := s!"Mod.{mangle sk}"
/-- The reduct of a model along the declared model `m`. -/
def reductName (m : Name) : String := s!"Red.{mangle m}"
/-- The constructor `s` of a data type free on a sketch, and its fold at a model. -/
def fctorName (d s : Name) : String := s!"C.{mangle d}.{mangle s}"
def foldMName (d : Name) : String := s!"FoldM.{mangle d}"
def symName (sk : Name) (s : Name) : String := s!"S.{mangle sk}.{mangle s}"
def defName (sk : Name) (d : Name) : String := s!"D.{mangle sk}.{mangle d}"
def runAtName (sk : Name) (d : Name) : String := s!"R.{mangle sk}.{mangle d}"

/-- Where an expression is read: the file, its sketch, and how the sketch's symbols and the
declaration's object variables are written: as constants, in a statement to prove, or as
variables, in a rule that holds at every instance; or, inside `at`, as the model's images. An
arrow symbol says whether its image reads the context it is emitted in. A name the scope does not
write stops emission. -/
structure Scope where
  c : Checked
  sk : Sketch
  ob : Name → Except String E
  ar : Name → Except String (E × Bool)
  var : Name → E
  /-- The model the sketch's symbols are read at, when they are its images: the generic model of
  the sketch is then that model, written whole. -/
  generic : Option E := none

def schematicOb (o : Name) : String := "o-" ++ mangle o
def schematicAr (s : Name) : String := "s-" ++ mangle s
def schematicVar (x : Name) : String := "x-" ++ mangle x

def Scope.schematic (c : Checked) (sk : Sketch) : Scope :=
  ⟨c, sk, fun o => pure (.var (schematicOb o)), fun s => pure (.var (schematicAr s), false), .var ∘ schematicVar, none⟩

/-- The symbols as constants, under the sketch that declares them; the object variables as
constants too if ground. -/
def Scope.constants (c : Checked) (sk : Sketch) (ground : Bool) : Scope :=
  ⟨c, sk, fun o => pure (.app (obName (c.homeOf sk o false) o) []), fun s => pure (.app (symName (c.homeOf sk s true) s) [], false),
   if ground then fun x => .app ("V." ++ mangle x) [] else .var ∘ schematicVar, none⟩

/-- How the recipe writes a definition of the sketch and what it holds of: over the sketch's
symbols as variables, at every model; a law-dependent one at the sketch's own symbols, as
constants (its object variables still variables). -/
def defScope (c : Checked) (sk : Sketch) (d : Def) : Scope :=
  if c.lawDependent sk d then Scope.constants c sk false else Scope.schematic c sk

/-- The symbols of a sketch, in the order every definition over it takes them, as this scope
writes them. -/
def Scope.symbolsOf (sc : Scope) (sk : Sketch) : Except String (List (E × Bool)) := do
  pure ((← sk.obs.mapM fun o => do pure (← sc.ob o, false)) ++ (← sk.ars.mapM fun (s, _) => sc.ar s))

/-- Whether a definition of the sketch `hsk` reads the context it is used in, its sketch's
symbols as the scope writes them: when it is declared in a context, or an image reads it. -/
def Scope.readsDefn (sc : Scope) (hsk : Sketch) (dd : Def) : Bool :=
  !dd.ctx.isUnit || ((sc.symbolsOf hsk).toOption.getD []).any (·.2)

/-- The index of a label in a row. -/
def labelIndex {α : Type} (row : List (Name × α)) (l : Name) : Except String Nat :=
  match row.findIdx? (·.1 == l) with
  | some i => pure i
  | none => throw s!"no label {l}"

/-- Whether the expression reads the context it is in: through `ask`, a definition of that
context, a symbol whose image reads it, or `at` a model that reads it. A `run` is a base arrow
and a weakening reads nothing. -/
def Scope.reads (sc : Scope) : Tm Ty → Bool := Tm.readsWith fun
  | .ask .. => true
  | .sym s _ _ => ((sc.ar s).toOption.map (·.2)).getD false
  | .defn home d _ _ _ =>
    match sc.c.defn? home d with
    | some (sk, d) => sc.readsDefn sk d
    | none => false
  | .at _ _ gam e _ _ _ _ _ _ => !gam.isUnit || !e.isUnit
  | _ => false

/-- Whether the expression holds, in its own context, a cone or a cocone over a diagram with edges. -/
def holdsDiagramCone (t : Tm Ty) : Bool := (t.sites (· == .same)).any fun s =>
  match s.tm? with
  | some (.mediate .record _ _ _ _ _ (.dia ..)) | some (.mediate .variant _ _ _ _ (.dia ..) _) => true
  | _ => false

/-- The parts of an exponential. -/
def expParts : Ty → Except String (Ty × Ty)
  | .exp p b => pure (p, b)
  | a => throw s!"{a.show} is not an exponential"

/-! ## Diagrams -/

/-- The shape of a diagram with edges, as the prover's recipe reads it: how many vertices, and each
edge by the indices of its source and target in the canonical order of the vertices. The labels
are not part of it: in the prover a vertex is a position, as a field of a record is. -/
structure DShape where
  n : Nat
  edges : List (Nat × Nat)
deriving BEq

def DShape.of (vs : List (Name × Ty)) (es : List (Name × Name × Tm Ty)) : DShape :=
  let ix (l : Name) := (vs.findIdx? (·.1 == l)).getD 0
  ⟨vs.length, es.map fun (s, t, _) => (ix s, ix t)⟩

def DShape.key (d : DShape) : String := toString d.n ++ String.join (d.edges.map fun (i, j) => s!".{i}-{j}")
def DShape.dia (d : DShape) : String := s!"Dia.{d.key}"
def DShape.leg (d : DShape) (i : Nat) : String := s!"Leg.{d.key}.{i}"
def DShape.coleg (d : DShape) (i : Nat) : String := s!"Coleg.{d.key}.{i}"
def DShape.med (d : DShape) : String := s!"Med.{d.key}"
def DShape.comed (d : DShape) : String := s!"CoMed.{d.key}"
def DShape.comedC (d : DShape) : String := s!"CoMedC.{d.key}"
def DShape.cone (d : DShape) : String := s!"Cone.{d.key}"
def DShape.cocone (d : DShape) : String := s!"Cocone.{d.key}"
def DShape.coconeC (d : DShape) : String := s!"CoconeC.{d.key}"

/-- The shape of the parts of a split: `(vertex o V) (vertex x A) (vertex y B) (edge x o f) (edge y o l.)`. -/
def splitShape : DShape := ⟨3, [(1, 0), (2, 0)]⟩

/-- The vertex objects and the edge arrows of a Dia term of the shape, if it is one. -/
def DShape.args? (d : DShape) : E → Option (List E × List E)
  | .app f args => if f == d.dia && args.length == d.n + d.edges.length then some (args.take d.n, args.drop d.n) else none
  | _ => none

/-- The vertices from which every vertex is reached along the edges (against them, `back`):
those whose legs determine an element of the limit; dually the injections that cover the
colimit. Greedy: vertices no edge enters first. -/
partial def DShape.cover (d : DShape) (back : Bool) : List Nat :=
  let reach (l : Nat) : List Nat :=
    let rec go (seen todo : List Nat) (fuel : Nat) : List Nat :=
      match todo, fuel with
      | [], _ | _, 0 => seen
      | x :: rest, fuel + 1 =>
        let next := d.edges.filterMap fun (s, t) =>
          let (a, b) := if back then (t, s) else (s, t)
          if a == x && !seen.contains b then some b else none
        go (seen ++ next.eraseDups) (rest ++ next.eraseDups) fuel
    go [l] [l] (d.n * d.n + 1)
  let entered (l : Nat) := d.edges.any fun (s, t) => (if back then s else t) == l
  let order := (List.range d.n).filter (!entered ·) ++ (List.range d.n).filter entered
  (order.foldl (init := ([], [])) fun (chosen, reached) l =>
    if reached.contains l then (chosen, reached) else (chosen ++ [l], reached ++ reach l)).1

/-- Whether `to` is reached from `from_` along the edges. -/
def DShape.reaches (d : DShape) (from_ to : Nat) : Bool :=
  let rec go (seen todo : List Nat) (fuel : Nat) : Bool :=
    match todo, fuel with
    | [], _ | _, 0 => seen.contains to
    | x :: rest, fuel + 1 =>
      let next := (d.edges.filterMap fun (s, t) => if s == x && !seen.contains t then some t else none).eraseDups
      go (seen ++ next) (rest ++ next) fuel
  go [from_] [from_] (d.n * d.n + 1)

/-- The recipe for the limits and colimits of every diagram of the shape: the universal properties,
which hold at every diagram, its vertex objects and its edges pattern variables, the edges arrows of
the base (an edge at a stage, under `At`, makes no diagram the prover reasons about). For the
limit: the legs' types; a leg followed by an edge; the legs at the roots asked of every arrow into
it and compared by a goal; two arrows with equal legs at the roots equal; the mediating arrow of
an admitted cone typed, and followed by a leg, the cone's leg. For the colimit dually, with the
injections at the sinks as its cover (the prelude's comparison, in a pair too), and the mediating
arrow of a cocone in a context, from the pair of the context and the colimit. The admitted cones
are the facts `Cone.k`, `Cocone.k`, `CoconeC.k`, which the driver emits after their obligations. -/
def DShape.cmds (d : DShape) : List String :=
  if d.edges.isEmpty then [] else
  let m := d.edges.length
  let vs := (List.range d.n).map fun i => E.var s!"v{i}"
  let es := (List.range m).map fun j => E.var s!"e{j}"
  let gs := (List.range d.n).map fun i => E.var s!"g{i}"
  let dv := E.var "d"
  let isD := E.eq dv (.app d.dia (vs ++ es))
  let v (i : Nat) := vs.getD i .one
  let based := isD :: (d.edges.zip es).flatMap fun ((i, j), e) => [E.pure e, E.ty e (v i) (v j)]
  let (lim, colim) := (E.app "Lim" [dv], E.app "Colim" [dv])
  let leg (i : Nat) := E.app (d.leg i) [dv]
  let coleg (i : Nat) := E.app (d.coleg i) [dv]
  let (f, w, t, x, y, u, vv, c) := (E.var "f", E.var "w", E.var "t", E.var "x", E.var "y", E.var "u", E.var "v", E.var "c")
  let arrs (k : Nat) := List.replicate k "Arr"
  let med := E.app d.med (dv :: gs)
  let comed := E.app d.comed (dv :: gs)
  let comedC := E.app d.comedC (dv :: c :: gs)
  let cone := E.app d.cone (dv :: gs)
  let cocone := E.app d.cocone (dv :: gs)
  let coconeC := E.app d.coconeC (dv :: c :: gs)
  let roots := d.cover false
  let sinks := d.cover true
  let n := d.key
  let g0 := gs.headD (.var "g0")
  [constructorCmd d.dia (List.replicate d.n "Ob" ++ arrs m) "Dia"]
    ++ (List.range d.n).flatMap (fun i => [constructorCmd (d.leg i) ["Dia"], constructorCmd (d.coleg i) ["Dia"]])
    ++ [constructorCmd d.med ("Dia" :: arrs d.n), constructorCmd d.comed ("Dia" :: arrs d.n),
        constructorCmd d.comedC ("Dia" :: "Ob" :: arrs d.n),
        s!"(relation {d.cone} ({" ".intercalate ("Dia" :: arrs d.n)}))",
        s!"(relation {d.cocone} ({" ".intercalate ("Dia" :: arrs d.n)}))",
        s!"(relation {d.coconeC} ({" ".intercalate ("Dia" :: "Ob" :: arrs d.n)}))"]
    ++ (List.range d.n).flatMap (fun i =>
      [ruleCmd s!"{n}-leg-{i}" "typing" (.eq f (leg i) :: based) [.ty f lim (v i), .pure f],
       ruleCmd s!"{n}-coleg-{i}" "typing" (.eq f (coleg i) :: based) [.ty f (v i) colim, .pure f],
       ruleCmd s!"{n}-wk-leg-{i}" "ev" (.eq w (.app "Wk" [.var "p", leg i]) :: based) [.union w (leg i)],
       ruleCmd s!"{n}-wk-coleg-{i}" "ev" (.eq w (.app "Wk" [.var "p", coleg i]) :: based) [.union w (coleg i)]])
    -- a mediating arrow is typed only once its cone is admitted
    ++ [ruleCmd s!"{n}-med" "typing" [.eq u med, cone, .ty g0 x (.var "a0")] [.ty u x lim],
        ruleCmd s!"{n}-comed" "typing" [.eq u comed, cocone, .ty g0 (.var "a0") y] [.ty u colim y],
        ruleCmd s!"{n}-comedC" "typing" [.eq u comedC, coconeC, .ty g0 (.var "a0") y] [.ty u (.prod c colim) y],
        ruleCmd s!"{n}-med-pure" "typing" (.eq u med :: gs.map .pure) [.pure u],
        ruleCmd s!"{n}-comed-pure" "typing" (.eq u comed :: gs.map .pure) [.pure u],
        ruleCmd s!"{n}-comedC-pure" "typing" (.eq u comedC :: gs.map .pure) [.pure u],
        ruleCmd s!"{n}-wk-med" "ev" (.eq w (.app "Wk" [.var "p", med]) :: gs.map .pure) [.union w med],
        ruleCmd s!"{n}-wk-comed" "ev" (.eq w (.app "Wk" [.var "p", comed]) :: gs.map .pure) [.union w comed]]
    -- the limit
    ++ (d.edges.zip es).zipIdx.map (fun (((i, j), e), k) =>
      -- at a typed head only: an arrow into the limit that has no type (a mediating arrow not
      -- admitted) has no legs that obey the edges
      ruleCmd s!"{n}-leg-edge-{k}" "ev" (.eq x (.ap (leg i) vv) :: .ty vv (.var "gg") lim :: based) [.union (.ap e x) (.ap (leg j) vv)])
    ++ (if m == 0 then [] else (List.range d.n).filterMap fun l =>
      match roots.filter (· != l) with
      | [] => none
      | others => some (ruleCmd s!"{n}-legs-{l}" "ev" (.eq x (.ap (leg l) u) :: .ty u (.var "gg") lim :: based) (others.map fun r => .ap (leg r) u)))
    ++ [ruleCmd s!"{n}-lim-ext" "ev"
          (roots.flatMap (fun r => [E.eq (.var s!"p{r}") (.ap (leg r) x), E.eq (.var s!"p{r}") (.ap (leg r) y)]) ++ based)
          [.union x y]]
    ++ (List.range d.n).map (fun i =>
      ruleCmd s!"{n}-med-leg-{i}" "ev" [.eq t (.ap (leg i) (.ap med vv)), cone] [.union t (.ap (gs.getD i g0) vv)])
    ++ [ruleCmd s!"{n}-lim-generic" "goal" ([E.app "Var" [u], .ty u (.var "g") lim] ++ based) (roots.map fun r => .ap (leg r) u),
        ruleCmd s!"{n}-lim-demand" "goal" ([E.eq u (.ap (.var "mm") vv), .ty (.var "mm") x lim] ++ based) (roots.map fun r => .ap (leg r) u)]
    ++ (let (l, r) := (E.var "l", E.var "r")
        let goal := [E.app "Goal" [l, r], .ty l (.var "a") lim] ++ based
        let after (k : Nat) (side : E) := E.app "Comp" [side, leg k]
        [ruleCmd s!"{n}-legs-demand" "goal" goal (roots.map fun k => .app "Ask" [after k l, after k r]),
         ruleCmd s!"{n}-legs" "goal" (goal ++ roots.map fun k => E.eq (after k l) (after k r)) [.union l r]])
    -- the colimit
    ++ (d.edges.zip es).zipIdx.flatMap (fun (((i, j), e), k) =>
      ruleCmd s!"{n}-coleg-edge-{k}" "ev" (.eq y (.ap (coleg j) (.ap e vv)) :: based) [.union y (.ap (coleg i) vv)]
        -- an edge that is an identity glues its two injections at every head
        :: ruleCmd s!"{n}-coleg-edge-{k}-id" "ev" ([.eq y (.ap (coleg j) vv), .eq e (.idA (v i))] ++ based) [.union y (.ap (coleg i) vv)]
        :: (if d.reaches j i then []
            else [ruleCmd s!"{n}-coleg-edge-{k}-rev" "ev" (.eq x (.ap (coleg i) vv) :: based) [.union x (.ap (coleg j) (.ap e vv))]]))
    ++ (match sinks with
      | [s] => [ruleCmd s!"{n}-colim-cover" "typing" (E.app "NeedCov" [colim] :: based)
                 [.app "UCov" [colim, coleg s], .app "Sub" [colim, coleg s]]]
      | [s, s'] => [ruleCmd s!"{n}-colim-cover" "typing" (E.app "NeedCov" [colim] :: based)
                 [.app "SCov" [colim, coleg s, coleg s'], .app "Sub" [colim, coleg s], .app "Sub" [colim, coleg s']]]
      | _ => [])
    ++ (List.range d.n).flatMap (fun i =>
      [ruleCmd s!"{n}-comed-coleg-{i}" "ev" [.eq t (.ap comed (.ap (coleg i) vv)), cocone] [.union t (.ap (gs.getD i g0) vv)],
       ruleCmd s!"{n}-comedC-coleg-{i}" "ev" [.eq t (.ap comedC (.pair (.var "e") (.ap (coleg i) vv))), coconeC]
         [.union t (.ap (gs.getD i g0) (.pair (.var "e") vv))]])

/-- The split of a tested arrow into a variant of two alternatives (the booleans, or a sum): its
type, and that it is an arrow of the base, the same at every stage; after the tested element of
part l, the injection at l; and the tested elements of the two parts are
jointly epic into the source, when a goal meets the split at its generic element. Each rule
matches the whole of both parts: the tested arrow `f` an arrow of the base, the second edge of
part l exactly the injection at l. -/
def splitCmds : List String :=
  let d := splitShape
  let (f, a, g, vv, s) := (E.var "f", E.var "a", E.var "g", E.var "v", E.var "s")
  let forms : List (String × E × E × E × E × E) :=
    [("bool", .bool, .one, .one, .app "Fls" [], .app "Tru" []),
     ("sum", .sum (.var "y0") (.var "y1"), .var "y0", .var "y1", .app "Inl" [.var "y0", .var "y1"], .app "Inr" [.var "y0", .var "y1"])]
  forms.flatMap fun (k, o, y0, y1, i0, i1) =>
    let d0 := E.app d.dia [o, a, y0, f, i0]
    let d1 := E.app d.dia [o, a, y1, f, i1]
    let t := E.sum (.app "Lim" [d0]) (.app "Lim" [d1])
    let split := E.app "Split" [f, t]
    -- its type, that it is of the base, and the same at every stage, when the tested arrow is
    [ruleCmd s!"ty-split-{k}" "typing" [.eq s split, .ty f a o, .pure f] [.ty s a t],
     ruleCmd s!"pure-split-{k}" "typing" [.eq s split, .pure f] [.pure s],
     ruleCmd s!"wk-split-{k}" "ev" [.eq (.var "w") (.wk split), .pure f] [.union (.var "w") split],
     ruleCmd s!"split-{k}-0" "ev" [.eq s (.ap split (.ap (.app (d.leg 1) [d0]) g)), .pure f]
       [.union s (.ap (.app "Inl" [.app "Lim" [d0], .app "Lim" [d1]]) g)],
     ruleCmd s!"split-{k}-1" "ev" [.eq s (.ap split (.ap (.app (d.leg 1) [d1]) g)), .pure f]
       [.union s (.ap (.app "Inr" [.app "Lim" [d0], .app "Lim" [d1]]) g)],
     ruleCmd s!"split-{k}-cover" "typing" [.app "NeedCov" [a], .eq s (.ap split vv), .app "Var" [vv], .pure f]
       [.app "SCov" [a, .app (d.leg 1) [d0], .app (d.leg 1) [d1]]]]

mutual

/-- An object as the prover writes it: a record is nested pairs, a variant nested sums, the
variant of true and false the booleans, an exponential Exp. -/
partial def obE (sc : Scope) : Ty → Except String E
  | .sym o =>
    if (sc.sk.dataOf o).isSome then do pure (.app s!"T.{mangle sc.sk.name}.{mangle o}" (← sc.sk.obs.mapM sc.ob)) else sc.ob o
  | .var x => pure (sc.var x)
  | .app t args => .app ("T." ++ mangle t) <$> args.mapM (obE sc)
  | .row .record row => prodE <$> row.mapM fun (_, a) => obE sc a
  | a@(.row .variant row) =>
    if isBool a then pure .bool
    else if row.isEmpty then throw "the empty variant has no rules yet"
    else sumE <$> row.mapM fun (_, a) => obE sc a
  | .exp a b => do pure (.exp (← obE sc a) (← obE sc b))
  | .dia k _ vs es => do pure (.app (if k == .record then "Lim" else "Colim") [← diaE sc vs es])

/-- A diagram with edges: the shape's constructor at the vertices' objects and the edges' arrows. -/
partial def diaE (sc : Scope) (vs : List (Name × Ty)) (es : List (Name × Name × Tm Ty)) : Except String E := do
  pure (.app (DShape.of vs es).dia ((← vs.mapM fun (_, a) => obE sc a) ++ (← es.mapM fun (_, _, e) => E.norm <$> base sc e)))

partial def parts (sc : Scope) (k : Former) (a : Ty) : Except String (List (Name × Ty) × List E) :=
  match a with
  | .row k' row => if k == k' then do pure (row, ← row.mapM fun (_, b) => obE sc b) else throw "not a row"
  | _ => throw "not a row"

/-- The domain of a constructor: a record is read field by field; self says where the data type
is and par which parameter an object is. -/
partial def shapeOf (sc : Scope) (name : Name) (self : Ty → Bool) (par : Ty → Option Nat) (a : Ty) :
    Except String Shape :=
  if self a then pure .self
  else if let some i := par a then pure (.par i)
  else match a with
    | .row .record [] => pure .unit
    | .row .record [(_, b)] => shapeOf sc name self par b
    | .row .record ((_, b) :: rest) => do
      pure (.pair (← shapeOf sc name self par b) (← shapeOf sc name self par (.row .record rest)))
    | a@(.app t args) =>
      if inside a then
        if args.all fun b => self b || !inside b then
          .under (mangle t) <$> args.mapM (shapeOf sc name self par)
        else throw s!"the data type {name} occurs deeper than as a parameter of {t}"
      -- At its parameters, another data type is read through its action, like the data type.
      else if params a then .under (mangle t) <$> args.mapM (shapeOf sc name self par)
      else .other <$> obE sc a
    | a =>
      if params a then throw s!"a field of {name}, {a.show}, holds a parameter under a variant or an exponential; it is not emitted yet"
      else if inside a then throw s!"the data type {name} occurs inside {a.show}, not as a field of its constructor"
      else .other <$> obE sc a
where
  params : Ty → Bool := Ty.holdsAlong (· == .ob) fun b => (b matches .var _) && (par b).isSome
  -- strictly inside: in a part of the object
  inside (a : Ty) : Bool := ((a.sites (· == .ob)).drop 1).any fun s => (s.ty?.map self).getD false

/-- A data type of a sketch, free on another, as the recipe reads it: its parameters are the
object symbols of its sketch. -/
partial def dataE (c : Checked) (sk : Sketch) (d : Data) : Except String EData := do
  let [(_, o)] := d.sorts
    | throw s!"the data type {d.name} defines several objects"
  let sc := Scope.schematic c sk
  let self : Ty → Bool
    | .sym x => x == o
    | _ => false
  let par : Ty → Option Nat
    | .sym x => sk.obs.findIdx? (· == x)
    | _ => none
  pure ⟨s!"{mangle sk.name}.{mangle o}", sk.obs.map schematicOb,
    ← d.ctors.mapM fun (k, dom, _) => do pure (k, ← shapeOf sc d.name self par dom)⟩

/-- A data type of the file as the recipe reads it. -/
partial def pdataE (c : Checked) (d : PData) : Except String EData := do
  let sc := Scope.schematic c { name := "" }
  let self : Ty → Bool
    | .app t _ => t == d.name
    | _ => false
  let par : Ty → Option Nat
    | .var x => d.params.findIdx? (· == x)
    | _ => none
  pure ⟨mangle d.name, d.params.map schematicVar,
    ← d.ctors.mapM fun (k, dom) => do pure (k, ← shapeOf sc d.name self par dom)⟩

/-- The data type that a fold goes out of, by the object or the data type it names, with the
instance of its parameters that the fold's source shows. -/
partial def foldedData (sc : Scope) (o : Name) (source : Ty) : Except String (EData × List E) :=
  match sc.sk.dataOf o, sc.c.datas.find? (·.name == o), source with
  | some d, _, _ => do pure (← dataE sc.c sc.sk d, ← sc.sk.obs.mapM sc.ob)
  | none, some d, .app _ args => do pure (← pdataE sc.c d, ← args.mapM (obE sc))
  | _, _, _ => throw s!"no data type defines {o}"

/-- A context as the prover writes it: none for the empty one. -/
partial def Scope.cx (sc : Scope) (c : Ty) : Except String (Option E) :=
  if c.isUnit then pure none else some <$> obE sc c

/-- A checked arrow of the empty context as the prover writes it. An arrow into an exponential
is the curry of its uncurried arrow. -/
partial def base (sc : Scope) (f : Tm Ty) : Except String E :=
  match f with
  | .id a => .idA <$> obE sc a
  | .seq f g => do pure (.app "Comp" [← base sc f, ← base sc g])
  | .sym s _ b =>
    let ctor := match b with
      | .sym o => (sc.sk.dataOf o).bind fun d => (d.ctors.find? fun (k, _) => d.symbol k == s).map fun (k, _) => (d, k)
      | _ => none
    match ctor with
    | some (d, k) => do pure ((← dataE sc.c sc.sk d).ctorAt (← sc.sk.obs.mapM sc.ob) k)
    | none => do
      let (e, reads) ← sc.ar s
      if reads then throw s!"the symbol {s} reads a context, outside it" else pure e
  | .defn .. => defnOrFold sc f
  | .fold .. => do
    if let .exp .. := f.tgt then pure (.curry (← unc sc f)) else defnOrFold sc f
  | .con t k _ b =>
    match b with
    | .app _ args => do pure (.app s!"C.{mangle t}.{mangle k}" (← args.mapM (obE sc)))
    | _ => throw s!"the constructor {k} into an object that is not {t}"
  | .proj l (.dia _ _ vs es) _ | .leg .record _ l (.dia _ _ vs es) _ => do
    pure (.app ((DShape.of vs es).leg (← labelIndex vs l)) [← diaE sc vs es])
  | .inj l _ (.dia _ _ vs es) | .leg .variant _ l _ (.dia _ _ vs es) => do
    pure (.app ((DShape.of vs es).coleg (← labelIndex vs l)) [← diaE sc vs es])
  | .mediate .record _ _ _ legs _ (.dia _ _ vs es) => do
    pure (.app (DShape.of vs es).med ((← diaE sc vs es) :: (← legs.mapM fun (_, g) => base sc g)))
  | .mediate .variant _ _ _ legs (.dia _ _ vs es) _ => do
    pure (.app (DShape.of vs es).comed ((← diaE sc vs es) :: (← legs.mapM fun (_, g) => base sc g)))
  | .split g _ b => do
    let .row .variant alts := b
      | throw "a split into an object that is not a variant"
    unless alts.length == 2 do throw "a split into a variant of other than two alternatives is not emitted"
    pure (.app "Split" [(← base sc g).norm, ← obE sc b])
  | .proj l a _ => do
    let (row, obs) ← parts sc .record a
    pure (projE obs (← labelIndex row l))
  | .cone a _ legs => do pure (coneE (← obE sc a) (← legs.mapM fun (_, f) => base sc f))
  | .inj l _ b =>
    if isBool b then pure (.app (if l == "true" then "Tru" else "Fls") [])
    else do
      let (row, obs) ← parts sc .variant b
      pure (injE obs (← labelIndex row l))
  | .case a _ legs => do
    let legs ← legs.mapM fun (_, f) => base sc f
    match isBool a, legs with
    | true, [f, t] => pure (.app "CaseBool" [t, f])
    | _, _ => if legs.isEmpty then throw "the empty case has no rules yet" else pure (caseE legs)
  | .lit n _ _ => throw s!"the numeral {n} of the host has no rules"
  | .map t a b fs =>
    match a, b with
    | .app _ xs, .app _ ys => do
      hasAction sc t
      pure (.app ("Map." ++ mangle t) ((← xs.mapM (obE sc)) ++ (← ys.mapM (obE sc)) ++ (← fs.mapM (base sc))))
    | _, _ => throw s!"the action of {t} between objects that are not {t}"
  | .ask a _ => do pure (.app "Bang" [← obE sc a])
  | .run a _ g => do
    let some (e, x) := a.unpair?
      | throw "a run from an object that is not a pair"
    -- A run of an arrow of the empty context is that arrow after the second projection.
    if e.isUnit then pure (.app "Comp" [.snd .one (← obE sc x), ← base sc g])
    else emit sc (← sc.cx e) g
  | .wk _ g => base sc g
  | .sub u g => do
    let a ← obE sc g.src
    -- Reindexing an arrow of the empty context, or one that does not read its context, changes
    -- nothing.
    if u.tgt.isUnit || !sc.reads g then base sc g
    else pure (.app "Comp" [.pair (.app "Comp" [.app "Bang" [a], ← base sc u]) (.idA a), ← emit sc (← sc.cx u.tgt) g])
  | .at .. => atE sc none f
  | .curry _ _ g => do pure (.curry (← base sc g))
  | .ev a _ =>
    match a with
    | .row .record [(_, .exp p b), _] => do pure (.apply (← obE sc p) (← obE sc b))
    | _ => throw "ev from an object that is not the pair of an exponential and its argument"
  | .foldM d k _ _ => do pure (.app (foldMName d) [← modelE sc k])
  | .atM k _ g _ _ => do base (← formScope sc k) g
  -- The discrete case: a projection, an injection, a cone, a case.
  | .leg .record _ l a b => base sc (.proj l a b)
  | .leg .variant _ l a b => base sc (.inj l a b)
  | .mediate .record _ _ _ legs a b => base sc (.cone a b legs)
  | .mediate .variant _ _ _ legs a b => base sc (.case a b legs)

/-- The model term of a model expression as the scope writes it: the generic model, the sketch's
constructor at its symbols as the scope writes them (or, read at a model, that model); the free
model at objects, the constructor at the data type's constructors; a reduct, the declared model's
reduct of the model reduced. -/
partial def modelE (sc : Scope) : MForm Ty → Except String E
  | .generic sk => do
    if let some e := sc.generic then return e
    let some s := sc.c.sketch? sk
      | throw s!"no sketch {sk}"
    pure (.app (modelName sk) ((← sc.symbolsOf s).map (·.1)))
  | k@(.free d inst) => do
    let some fd := sc.c.fdatas.find? (·.name == d)
      | throw s!"no data type {d}"
    let some fr := sc.c.sketch? fd.free
      | throw s!"no sketch {fd.free}"
    let (_, obs) ← sc.c.formObs k
    let instE ← inst.mapM (obE sc)
    pure (.app (modelName fd.free) ((← obs.mapM fun (_, a) => obE sc a) ++ fr.ars.map fun (s, _) => .app (fctorName d s) instE))
  | .reduct m k => do pure (.app (reductName m) [← modelE sc k])

/-- The scope of the sketch a model expression is a model of, its symbols read as the model's
images here, and its generic model the model itself. -/
partial def formScope (sc : Scope) (k : MForm Ty) : Except String Scope := do
  let (ks, obs) ← sc.c.formObs k
  let some ksk := sc.c.sketch? ks
    | throw s!"no sketch {ks}"
  let model ← modelE sc k
  let obImg ← obs.mapM fun (o, a) => do pure (o, ← obE sc a)
  let arImg : List (Name × E) ← match k with
    | .generic _ => ksk.ars.mapM fun (s, _) => do pure (s, (← sc.ar s).1)
    | .free d inst => do
      let instE ← inst.mapM (obE sc)
      pure (ksk.ars.map fun (s, _) => (s, .app (fctorName d s) instE))
    | .reduct m k' => do
      let inner ← formScope sc k'
      let some mor := sc.c.morphisms.find? (·.name == m)
        | throw s!"no model {m}"
      mor.ars.mapM fun (s, img) => do pure (s, (← base inner img).norm)
  let shown := k.showWith Ty.show
  pure ⟨sc.c, ksk,
    fun o => match obImg.lookup o with
      | some e => pure e
      | none => throw s!"{o} has no image at {shown}",
    fun s => match arImg.lookup s with
      | some e => pure (e, false)
      | none => throw s!"{s} has no image at {shown}",
    sc.var, some model⟩

/-- The data type's action on arrows is emitted. -/
partial def hasAction (sc : Scope) (t : Name) : Except String Unit := do
  let some d := sc.c.datas.find? (·.name == t)
    | throw s!"no data type {t}"
  unless (← pdataE sc.c d).hasMap do throw s!"the action of {t} on arrows is not emitted: a field holds a parameter otherwise than through a data type"

/-- A definition's constant at its instance, read in `sc`, and the symbols of its sketch as `μ`
writes them (`sc` itself, or the images of a model in place), with its sketch and the definition. -/
partial def defnE (sc μ : Scope) (home d : Name) (inst : List Ty) : Except String (Name × List E × Sketch × Def) := do
  let some (hsk, dd) := sc.c.defn? home d
    | throw s!"no definition {d} of {home}"
  pure (defName home d, (← inst.mapM (obE sc)) ++ (← μ.symbolsOf hsk).map (·.1), hsk, dd)

/-- A definition's constant as its declaration has it: from the pair of its context and its
source when it is declared in a context, uncurried when it is declared into an exponential. -/
partial def declared (dd : Def) : Bool × Bool :=
  (!dd.ctx.isUnit, match dd.tgt with | .exp .. => true | _ => false)

/-- A reference to a definition, its instance and ends read in `sc` and its sketch's symbols as `μ`
writes them: in the empty context (`cx` none) curried, a definition declared in a context used
at the empty one (its pair the unit and the input); in the context `cx`, by the laws of `run`. -/
partial def defnAt (sc μ : Scope) (cx : Option E) (f : Tm Ty) : Except String E := do
  let .defn home d inst a _ := f
    | throw "not a definition"
  let (n, args, hsk, dd) ← defnE sc μ home d inst
  match cx with
  | none =>
    match declared dd with
    | (false, false) => pure (.app n args)
    | (false, true) => pure (.curry (.app n args))
    | (true, false) => do
      let aE ← obE sc a
      pure (.app "Comp" [.pair (.app "Bang" [aE]) (.idA aE), .app n args])
    | (true, true) => throw s!"{d}, in a context and into an exponential, is not emitted"
  | some cxE =>
    if !μ.readsDefn hsk dd then return .app "Comp" [.snd cxE (← obE sc a), ← defnAt sc μ none f]
    if !dd.ctx.isUnit then
      if (← μ.symbolsOf hsk).any (·.2) then throw s!"{d}, in a context, at a model in a context is not emitted"
      pure (.app n args)
    else if let .exp .. := dd.tgt then throw s!"{d}, into an exponential, at a model in a context is not emitted"
    else
      -- Each image is handed as an arrow of the context: one that does not read it, weakened.
      let obs ← inst.mapM (obE sc)
      let ars ← hsk.ars.mapM fun (s, dom, _) => do
        let (e, reads) ← μ.ar s
        if reads then pure e else pure (.app "Comp" [.snd cxE (← obE μ dom), e])
      if dd.holdsDiagram then
        throw s!"{d}, which holds a diagram, at a model in a context is not emitted"
      pure (.app (runAtName home d) (cxE :: obs ++ (← hsk.obs.mapM μ.ob) ++ ars))

/-- The same uncurried: the definition's own constant when it is declared into an exponential. -/
partial def defnUnc (sc μ : Scope) (f : Tm Ty) : Except String E := do
  let .defn home d inst _ _ := f
    | throw "not a definition"
  let (n, args, _, dd) ← defnE sc μ home d inst
  if declared dd == (false, true) then pure (.app n args) else uncurried sc f (← defnAt sc μ none f)

/-- The uncurried arrow of `f`, into an exponential, from its curried arrow `e`: `e` beside the
argument, then evaluation. -/
partial def uncurried (sc : Scope) (f : Tm Ty) (e : E) : Except String E := do
  let (p, b) ← expParts f.tgt
  let (pE, bE, aE) := (← obE sc p, ← obE sc b, ← obE sc f.src)
  pure (.app "Comp" [.pair (.app "Comp" [.fst aE pE, e]) (.snd aE pE), .apply pE bE])

/-- A definition or a fold, of the empty context, curried. -/
partial def defnOrFold (sc : Scope) (f : Tm Ty) : Except String E :=
  match f with
  | .defn .. => defnAt sc sc none f
  | .fold o a b legs => do
    let legs ← legs.mapM fun (_, f) => base sc f
    let (d, pars) ← foldedData sc o a
    pure (d.foldAt pars (← obE sc b) legs)
  | _ => throw "not a definition or a fold"

/-- The uncurried arrow of an arrow of the empty context into an exponential: from the pair of
its source and the exponential's argument. -/
partial def unc (sc : Scope) (f : Tm Ty) : Except String E := do
  let (p, b) ← expParts f.tgt
  let (pE, bE, aE) := (← obE sc p, ← obE sc b, ← obE sc f.src)
  let fallback (_ : Unit) : Except String E := do uncurried sc f (← base sc f)
  match f with
  | .curry _ _ g => base sc g
  | .seq g h => do
    pure (.app "Comp" [.pair (.app "Comp" [.fst aE pE, ← base sc g]) (.snd aE pE), ← unc sc h])
  | .wk _ g => unc sc g
  | .defn .. => defnUnc sc sc f
  | .fold o a _ legs => do
    let (d, pars) ← foldedData sc o a
    let legs ← legs.mapM fun (_, g) => unc sc g
    pure (.app d.ufoldName (pars ++ pE :: bE :: legs))
  -- At a model sending a sort to an exponential, the expression's own target is no exponential:
  -- the whole is the curried arrow, uncurried.
  | .at _ _ _ _ _ _ _ g _ _ =>
    if sc.c.structural && !(g.tgt matches .exp ..) then fallback () else atU sc f
  | _ => fallback ()

/-- An arrow in the context `cx`, as the base arrow from the pair of `cx` and its source, by the
laws of `run`: one that does not read its context after the second projection; `ask` the first
projection; composites, cones, `sub`; and the forms whose law needs a head as the prelude's
and the recipe's constructors that apply it there. -/
partial def emit (sc : Scope) (cx : Option E) (f : Tm Ty) : Except String E := do
  let some cxE := cx
    | base sc f
  let aE ← obE sc f.src
  let pairE := E.prod cxE aE
  -- A cone or cocone over a diagram with edges in a context is the one from the pair, whether its
  -- legs read the context or not: what it owes was proved from the pair (vacuously, when the
  -- context has no point), and its guard says so.
  if !sc.reads f && !holdsDiagramCone f then return .app "Comp" [.snd cxE aE, ← base sc f]
  match f with
  | .ask .. => pure (.fst cxE aE)
  | .seq g h =>
    let inCx (x : Tm Ty) := sc.reads x || holdsDiagramCone x
    if !inCx g then
      pure (.app "Comp" [.pair (.fst cxE aE) (.app "Comp" [.snd cxE aE, ← base sc g]), ← emit sc cx h])
    else if !inCx h then pure (.app "Comp" [← emit sc cx g, ← base sc h])
    else pure (.app "Comp" [.pair (.fst cxE aE) (← emit sc cx g), ← emit sc cx h])
  | .cone _ _ legs => do pure (coneE pairE (← legs.mapM fun (_, g) => emit sc cx g))
  | .case a _ legs => do
    let legs ← legs.mapM fun (_, g) => emit sc cx g
    match isBool a, legs with
    | true, [f, t] => pure (.app "CaseBC" [t, f])
    | _, [] => throw "the empty case has no rules yet"
    | _, _ => pure (legs.dropLast.foldr (fun g acc => .app "CaseC" [g, acc]) (legs.getLastD (.idA .one)))
  | .fold o a b legs => do
    if let .exp .. := b then throw "a fold into an exponential in a context is not emitted"
    let legs ← legs.mapM fun (_, g) => emit sc cx g
    let (d, pars) ← foldedData sc o a
    pure (.app d.foldCName (pars ++ cxE :: (← obE sc b) :: legs))
  | .map t a b fs =>
    match a, b with
    | .app _ xs, .app _ ys => do
      hasAction sc t
      pure (.app ("MapC." ++ mangle t) ((← xs.mapM (obE sc)) ++ (← ys.mapM (obE sc)) ++ cxE :: (← fs.mapM (emit sc cx))))
    | _, _ => throw s!"the action of {t} between objects that are not {t}"
  | .sym s _ _ => do pure (← sc.ar s).1
  | .defn .. => defnAt sc sc cx f
  | .sub u g => do
    if u.tgt.isUnit then pure (.app "Comp" [.snd cxE aE, ← base sc g])
    else pure (.app "Comp" [.pair (.app "Comp" [.fst cxE aE, ← base sc u]) (.snd cxE aE), ← emit sc (← sc.cx u.tgt) g])
  | .curry _ _ g => do
    let (p, _) ← expParts f.tgt
    let pE ← obE sc p
    let assoc := E.pair (.app "Comp" [.fst pairE pE, .fst cxE aE]) (.pair (.app "Comp" [.fst pairE pE, .snd cxE aE]) (.snd pairE pE))
    pure (.curry (.app "Comp" [assoc, ← emit sc cx g]))
  | .at .. => atE sc cx f
  | .mediate .record _ _ _ legs _ (.dia _ _ vs es) => do
    pure (.app (DShape.of vs es).med ((← diaE sc vs es) :: (← legs.mapM fun (_, g) => emit sc cx g)))
  | .mediate .variant _ _ _ legs (.dia _ _ vs es) _ => do
    pure (.app (DShape.of vs es).comedC ((← diaE sc vs es) :: cxE :: (← legs.mapM fun (_, g) => emit sc cx g)))
  | .mediate .record _ _ _ legs a b => emit sc cx (.cone a b legs)
  | .mediate .variant _ _ _ legs a b => emit sc cx (.case a b legs)
  | _ => throw s!"{f.show} reads a context and is not emitted in one"

/-- The scope of the expression of `at`, emitted in the context `cx`: the source's symbols as
the images, in the scope around, in `cx` too when the expression is in the empty context (they
are then in the context of the whole), and base arrows otherwise. -/
partial def atScope (sc : Scope) (cx : Option E) (f : Tm Ty) : Except String (Scope × Tm Ty) := do
  let .at _ src gam e obs ars written g _ _ := f
    | throw "not at a model"
  let some srcSk := sc.c.sketch? src
    | throw s!"no sketch {src}"
  if !gam.isUnit && !e.isUnit then throw "at a model in a context of an expression in a context is not emitted"
  let imgCx := if e.isUnit then cx else none
  let obImages ← obs.mapM fun (o, a) => do pure (o, ← obE sc a)
  -- An image that does not read the context is kept as a base arrow, and weakened where used.
  let arImages ← ars.mapM fun (s, img) => do
    if imgCx.isSome && sc.reads img then pure (s, (← emit sc imgCx img).norm, true)
    else pure (s, (← base sc img).norm, false)
  -- At a model in place a symbol it does not list goes to itself, which the sketch around has from
  -- the source (one the source declares after the use, when it is the sketch around), as long as
  -- the model moves nothing at its ends.
  let mine (x : Name) (isAr : Bool) := f matches .at "" .. && sc.c.homeOf sc.sk x isAr == sc.c.homeOf srcSk x isAr
  let movesArrow := written.any fun x => (srcSk.ars.lookup x).isSome
  let unmoved (a : Ty) : Bool := (a.subst obs).beq a && (!movesArrow || a.diagrams.isEmpty)
  let inner : Scope := ⟨sc.c, srcSk,
    fun o => match obImages.lookup o with
      | some x => pure x
      | none => if mine o false && sc.sk.obs.contains o then sc.ob o else throw s!"{o} has no image at the model of {src}",
    fun s => match arImages.lookup s, sc.sk.ars.lookup s with
      | some x, _ => pure x
      | none, some (a, b) =>
        if mine s true && unmoved a && unmoved b then sc.ar s
        else throw s!"{s}, declared after this use of the model of {src}, has no image there: the model moves its ends"
      | none, none => throw s!"{s} has no image at the model of {src}", sc.var, none⟩
  pure (inner, g)

/-- `at` in the context `cx`: at a model declared before, the expression read in the model's scope;
at a model in place, the reference read here, the definition's symbols at the images. -/
partial def atE (sc : Scope) (cx : Option E) (f : Tm Ty) : Except String E := do
  let (inner, g) ← atScope sc cx f
  if f matches .at "" .. then defnAt sc inner cx g else emit inner cx g

partial def atU (sc : Scope) (f : Tm Ty) : Except String E := do
  let (inner, g) ← atScope sc none f
  if f matches .at "" .. then defnUnc sc inner g else unc inner g
end

/-! ## The types of emitted arrows

Every arrow the recipe writes into a theory (a definition's body, the legs of a fold, the sides
of a law, a theorem or a goal) is typed here from its constructors, and must have the type its
declaration says. egglog's own typing rules would merely record an ill-typed term, and a rule
built from it can then equate arrows of different types: an unsound emission
is of that kind. An ill-typed arrow is not emitted, and what needs it is not proved. -/

/-- How a constructor of arrows is typed: by its object parameters and its arrows with their
types over them, from a source to a target; or as a fold or a map of a data type, whose legs
are typed by the data type's shapes. -/
inductive Sig where
  | arrow (obs : List String) (ars : List (String × E × E)) (src tgt : E)
  /-- A definition that holds only at its sketch's own symbols: at its object variables and then
  exactly the arguments `fixed`. -/
  | home (obs : List String) (fixed : List E) (src tgt : E)
  | fold (d : EData)
  | foldC (d : EData)
  | ufold (d : EData)
  | map (d : EData)
  | mapC (d : EData)
  /-- The leg or the injection at a vertex of a diagram of the shape, and the mediating arrows of
  a cone, a cocone and a cocone in a context. -/
  | leg (d : DShape) (i : Nat)
  | coleg (d : DShape) (i : Nat)
  | med (d : DShape)
  | comed (d : DShape)
  | comedC (d : DShape)
  | split
  /-- The diagram of the shape at its vertices and edges: an object, its edges typed between them. -/
  | dia (d : DShape)
  /-- The models of the sketch `sk`: at an object for each object symbol, then an arrow for each
  arrow symbol, typed over them. `carrier` is the one sort with arrows into it, when there is one,
  and `params` the sorts with none, by position. -/
  | model (sk : Name) (obs : List String) (ars : List (String × E × E)) (carrier : Option Nat) (params : List Nat)
  /-- The reduct along a declared model from `src` to `tgt`: of a model of `tgt` at the objects
  `tobs`, a model of `src` at `images`. -/
  | reduct (tgt src : Name) (tobs : List String) (images : List E)
  /-- The fold out of a data type free on `sk`, at a model of it: from the data type (`tname`) at
  the model's objects for its parameters, into its object for the data type's sort. -/
  | foldM (sk : Name) (tname : String) (params : List Nat) (sort : Nat)

/-- The expression with expressions put for variables. -/
partial def E.subst (σ : List (String × E)) : E → E
  | .var x => (σ.lookup x).getD (.var x)
  | .app f args => .app f (args.map (E.subst σ))

/-- Every shape of a diagram with edges that occurs in the program, once: in the objects and
expressions of every declaration, as written. -/
def Checked.shapes (c : Checked) : List DShape :=
  let ob (a : Ty) : Site := ⟨"", .ty a⟩
  let tm (t : Tm Ty) : Site := ⟨"", .tm t⟩
  let ofSketch (sk : Sketch) : List Site :=
    sk.ars.flatMap (fun (_, a, b) => [ob a, ob b])
      ++ sk.diagrams.map (fun d => ob (d.ob .record))
      ++ sk.defs.flatMap (fun d => [ob d.src, ob d.tgt, ob d.ctx, tm d.body])
      ++ sk.laws.flatMap (fun l => [tm l.lhs, tm l.rhs])
      ++ sk.theorems.flatMap (fun t => t.steps.map tm)
  let roots := c.sketches.flatMap ofSketch ++ c.morphisms.flatMap (fun m => m.ars.map (tm ·.2))
    ++ c.datas.flatMap (fun d => d.ctors.map (ob ·.2))
    ++ c.sketches.flatMap (fun sk => sk.datas.flatMap fun d => d.ctors.flatMap fun (_, a, b) => [ob a, ob b])
  ((Site.universe {} Via.written roots).filterMap fun s => s.diagram?.map fun d => DShape.of d.vertices d.edges).eraseDups

/-- A sketch whose laws are rules at its lawful models. -/
def Checked.lawful (c : Checked) (sk : Sketch) : Bool := c.structural && sk.host.isNone && !sk.laws.isEmpty

/-- The sorts of a sketch from which its arrow symbols go: a record of sorts, or one. -/
def Sketch.sortsOf (sk : Sketch) : Ty → Option (List Name)
  | .sym o => if sk.obs.contains o then some [o] else none
  | .row .record r => r.mapM fun (_, b) => match b with
    | .sym o => if sk.obs.contains o then some o else none
    | _ => none
  | _ => none

/-- The one sort a sketch has arrow symbols into, when every arrow symbol goes from a record of
sorts into it: the carrier of a homomorphism; and the other sorts, its parameters, by position. -/
def Sketch.carrierIx (sk : Sketch) : Option Nat × List Nat :=
  let into (o : Name) := sk.ars.any fun (_, _, b) => b.beq (.sym o)
  let ix := sk.obs.zipIdx
  let params := (ix.filter (!into ·.1)).map (·.2)
  match ix.filter (into ·.1) with
  | [(o, i)] => if sk.ars.all fun (_, a, b) => (sk.sortsOf a).isSome && b.beq (.sym o) then (some i, params) else (none, params)
  | _ => (none, params)

/-- The typing of the constructors the recipe makes for the program. -/
def Checked.sigs (c : Checked) : List (String × Sig) :=
  let datas := (c.datas.filterMap fun d => (pdataE c d).toOption)
    ++ c.sketches.flatMap fun sk => sk.datas.filterMap fun d => (dataE c sk d).toOption
  let ofData (d : EData) : List (String × Sig) :=
    [(d.foldName, .fold d), (d.foldCName, .foldC d), (d.ufoldName, .ufold d), (d.mapName, .map d), (d.mapCName, .mapC d)]
      ++ d.ctors.map fun (k, s) => (d.ctorName k, .arrow d.params [] (s.ob d.ob d.pars) d.ob)
  let ofSketch (sk : Sketch) : List (String × Sig) := Id.run do
    let sc := Scope.schematic c sk
    let symTy (s : Name) (a b : Ty) : Option (String × E × E) := do
      pure (schematicAr s, ← (obE sc a).toOption, ← (obE sc b).toOption)
    let ars := sk.ars.filterMap fun (s, a, b) => symTy s a b
    let consts := Scope.constants c sk true
    let (_, _, iArs) := sk.inherited
    let syms := (sk.ars.drop iArs).filterMap fun (s, a, b) => do
      pure (symName sk.name s, Sig.arrow [] [] (← (obE consts a).toOption) (← (obE consts b).toOption))
    let defs := sk.defs.filterMap fun d => do
      let sc := defScope c sk d
      let obs := d.vars.map schematicVar ++ sk.obs.map schematicOb
      let (src, tgt) ← (obE sc d.src).toOption.bind fun a => (obE sc d.tgt).toOption.map ((a, ·))
      let decl ← match d.ctx.isUnit, d.tgt with
        | false, _ => (obE sc d.ctx).toOption.map fun cx => (E.prod cx src, tgt)
        | true, .exp p b => do pure (E.prod src (← (obE sc p).toOption), ← (obE sc b).toOption)
        | true, _ => some (src, tgt)
      if c.lawDependent sk d then
        return [(defName sk.name d.name, Sig.home (d.vars.map schematicVar) (← (sc.symbolsOf sk).toOption).unzip.1 decl.1 decl.2)]
      pure [(defName sk.name d.name, Sig.arrow obs ars decl.1 decl.2),
            (runAtName sk.name d.name, Sig.arrow ("g" :: obs) (ars.map fun (s, a, b) => (s, .prod (.var "g") a, b))
              (.prod (.var "g") src) tgt)]
    syms ++ defs.flatten
  let ofShape (d : DShape) : List (String × Sig) :=
    (List.range d.n).flatMap (fun i => [(d.leg i, .leg d i), (d.coleg i, .coleg d i)])
      ++ [(d.med, .med d), (d.comed, .comed d), (d.comedC, .comedC d), (d.dia, .dia d)]
  -- models, reducts, and the data types free on sketches
  let structSigs : List (String × Sig) := if !c.structural then [] else
    (c.sketches.filter (·.host.isNone)).filterMap (fun sk => do
        let sc := Scope.schematic c sk
        let ars ← sk.ars.mapM fun (s, a, b) => do pure (schematicAr s, ← (obE sc a).toOption, ← (obE sc b).toOption)
        let (car, pars) := sk.carrierIx
        pure (modelName sk.name, Sig.model sk.name (sk.obs.map schematicOb) ars car pars))
      ++ (c.morphisms.filter (·.written.isSome)).filterMap (fun m => do
        let tsk ← c.sketch? m.tgt
        let sc := Scope.schematic c tsk
        let imgs ← m.obs.mapM fun (_, a) => (obE sc a).toOption
        pure (reductName m.name, Sig.reduct m.tgt m.src (tsk.obs.map schematicOb) imgs))
      ++ c.fdatas.flatMap fun d =>
        let sc := Scope.schematic c { name := "" }
        let ctors := d.ctors.filterMap fun (k, a, b) => do
          pure (fctorName d.name k, Sig.arrow (d.params.map schematicVar) [] (← (obE sc a).toOption) (← (obE sc b).toOption))
        let fr := (c.sketch? d.free).getD { name := "" }
        let ix (o : Name) := (fr.obs.findIdx? (· == o)).getD 0
        let pix := d.params.map fun x => ix (((d.binds.find? (·.2 == x)).map (·.1)).getD "")
        ctors ++ [(foldMName d.name, Sig.foldM d.free ("T." ++ mangle d.name) pix (ix d.sort))]
  datas.flatMap ofData ++ c.sketches.flatMap ofSketch ++ c.shapes.flatMap ofShape ++ [("Split", .split)] ++ structSigs

/-- What typing an emitted term needs of its monad: that two objects be the same (equal, or made
equal by unification when the term is a rule's pattern), the type of an arrow variable, an object
as far as it is known, and a fresh unknown object. -/
structure TyOps (m : Type → Type) where
  same : String → E → E → m Unit
  var : String → m (E × E)
  resolve : E → m E
  fresh : m E

/-- The sketch and the objects of an emitted model, its images typed by `ty`: a model is typed only
whole, by its constructor or as a reduct of one. -/
partial def E.modelWith {m : Type → Type} [Monad m] [MonadExceptOf String m] (ops : TyOps m)
    (sigs : List (String × Sig)) (ty : E → m (E × E)) (e : E) : m (Name × List E) := do
  match ← ops.resolve e with
  | .app f args =>
    match sigs.lookup f with
    | some (.model sk obs ars _ _) =>
      unless args.length == obs.length + ars.length do throwThe String s!"{f} has {args.length} arguments"
      let objs := args.take obs.length
      let σ := obs.zip objs
      for ((_, a, b), g) in ars.zip (args.drop obs.length) do
        let (a', b') ← ty g
        ops.same s!"an image of {f}" a' (a.subst σ); ops.same s!"an image of {f}" b' (b.subst σ)
      Pure.pure (sk, objs)
    | some (.reduct tgt src tobs images) =>
      let [k] := args | throwThe String s!"{f} has {args.length} arguments"
      let (t, kobs) ← E.modelWith ops sigs ty k
      unless t == tgt do throwThe String s!"{f} is at a model of {tgt}, here of {t}"
      Pure.pure (src, images.map (E.subst (tobs.zip kobs)))
    | _ => throwThe String s!"{f} is not a model the recipe types"
  | e' => throwThe String s!"{e'.show} is not a model the recipe types (a variable no equation binds)"

/-- Whether a head is a constructor of models. -/
def isModelHead (f : String) : Bool := f.startsWith "Mod." || f.startsWith "Red."

/-- The source and target of an emitted arrow, by the typing of its constructors: the prelude's,
and the recipe's for the program (`sigs`). -/
partial def E.typeWith {m : Type → Type} [Monad m] [MonadExceptOf String m] (ops : TyOps m)
    (sigs : List (String × Sig)) : E → m (E × E)
  | .var x => ops.var x
  | e@(.app f args) => do
    let ty := E.typeWith ops sigs
    let fail {α : Type} (msg : String) : m α := throwThe String s!"{msg}, in {clip e}"
    let same (what : String) (a b : E) : m Unit := ops.same s!"{what}, in {clip e}" a b
    -- The two parts of an object that must be a record.
    let prodOf (what : String) (x : E) : m (E × E) := do
      match ← ops.resolve x with
      | .app "Prod" [a, b] => Pure.pure (a, b)
      | x' => do
        let a ← ops.fresh
        let b ← ops.fresh
        same what x' (.prod a b)
        Pure.pure (a, b)
    -- The vertices of a Dia term of the shape, each edge typed between its vertices.
    let diagramIn (d : DShape) (dia : E) : m (List E) := do
      let dia' ← ops.resolve dia
      -- A pattern's diagram not yet known is one of the shape at unknown vertices and edges.
      if let .var _ := dia' then
        let parts ← (List.range (d.n + d.edges.length)).mapM fun _ => ops.fresh
        same s!"a diagram of the shape {d.key}" dia' (.app d.dia parts)
      let some (vs, es) := d.args? (← ops.resolve dia) | fail s!"{dia.show} is not a diagram of the shape {d.key}"
      for ((i, j), edge) in d.edges.zip es do
        let (a, b) ← ty edge
        same s!"an edge of {d.key}" a (vs.getD i .one); same s!"an edge of {d.key}" b (vs.getD j .one)
      Pure.pure vs
    -- An object written in an arrow: each diagram in it has its edges between its vertices.
    let rec obj (fuel : Nat) (x : E) : m Unit := do
      match fuel, ← ops.resolve x with
      | 0, _ => fail "an object nested too deep to be typed"
      | fuel + 1, x'@(.app g xs) =>
        match sigs.lookup g with
        | some (.dia d) => do let _ ← diagramIn d x'; xs.take d.n |>.forM (obj fuel)
        | _ => if ["Prod", "Sum", "Exp", "Lim", "Colim"].contains g || g.startsWith "T." then xs.forM (obj fuel) else Pure.pure ()
      | _, _ => Pure.pure ()
    let obj := obj 64
    match f, args with
    | "Id", [a] => do obj a; Pure.pure (a, a)
    | "Comp", [g, h] => do
      let (a, b) ← ty g
      let (b', c) ← ty h
      same "a composite's middle" b b'
      Pure.pure (a, c)
    -- x then f, and the same asked for by a goal
    | "App", [g, x] | "Ev", [g, x] => do
      let (a, b) ← ty x
      let (b', c) ← ty g
      same "an application's middle" b b'
      Pure.pure (a, c)
    | "Fst", [a, b] => do obj a; obj b; Pure.pure (.prod a b, a)
    | "Snd", [a, b] => do obj a; obj b; Pure.pure (.prod a b, b)
    | "Pair", [g, h] => do
      let (a, b) ← ty g
      let (a', c) ← ty h
      same "a cone's sources" a a'
      Pure.pure (a, .prod b c)
    | "Bang", [a] => do obj a; Pure.pure (a, .one)
    | "Tru", [] | "Fls", [] => Pure.pure (.one, .bool)
    | "Inl", [a, b] => do obj a; obj b; Pure.pure (a, .sum a b)
    | "Inr", [a, b] => do obj a; obj b; Pure.pure (b, .sum a b)
    | "Case", [g, h] => do
      let (a, r) ← ty g
      let (b, r') ← ty h
      same "a case's targets" r r'
      Pure.pure (.sum a b, r)
    | "CaseBool", [g, h] => do
      let (a, r) ← ty g
      let (a', r') ← ty h
      same "a boolean case's leg" a .one; same "a boolean case's leg" a' .one; same "a case's targets" r r'
      Pure.pure (.bool, r)
    | "CaseBC", [g, h] => do
      let (a, r) ← ty g
      let (a', r') ← ty h
      same "a case's legs" a a'; same "a case's targets" r r'
      let (c, one) ← prodOf "a boolean case in a context" a
      same "a boolean case in a context" one .one
      Pure.pure (.prod c .bool, r)
    | "CaseC", [g, h] => do
      let (a, r) ← ty g
      let (b, r') ← ty h
      same "a case's targets" r r'
      let (c, x) ← prodOf "a case in a context" a
      let (c', y) ← prodOf "a case in a context" b
      same "a case's contexts" c c'
      Pure.pure (.prod c (.sum x y), r)
    | "Curry", [g] => do
      let (a, b) ← ty g
      let (x, p) ← prodOf "curry" a
      Pure.pure (x, .exp p b)
    | "Apply", [p, b] => do obj p; obj b; Pure.pure (.prod (.exp p b) p, b)
    -- g with its first argument at the head x, or its second: an arrow of the stage
    | "At", [g, x] | "AtR", [g, x] => do
      let (a, b) ← ty g
      let (s, t) ← ty x
      let (c, y) ← prodOf "an arrow at a stage" a
      let (pt, rest) := if f == "At" then (c, y) else (y, c)
      same "an arrow at a stage" t pt
      let _ := s
      Pure.pure (rest, b)
    | "Wk", [p, g] => do let _ ← ty p; ty g
    | "Pre", [p, x] => do
      let (a, b) ← ty p
      let (b', c) ← ty x
      same "a head moved to a stage" b b'
      Pure.pure (a, c)
    | "Ite", [c, g, h] => do
      let (a, b) ← ty c
      same "a test" b .bool
      let (a', r) ← ty g
      let (a'', r') ← ty h
      same "a test's branches" a a'; same "a test's branches" a a''; same "a test's branches" r r'
      Pure.pure (a, r)
    | _, _ =>
      match sigs.lookup f with
      | some (.arrow obs ars src tgt) => do
        unless args.length == obs.length + ars.length do fail s!"{f} has {args.length} arguments"
        -- An object of the declaration may hold a diagram whose edges are its arrow parameters.
        let σ := obs.zip (args.take obs.length) ++ (ars.map (·.1)).zip (args.drop obs.length)
        (args.take obs.length).forM obj
        for ((_, a, b), g) in ars.zip (args.drop obs.length) do
          let (a', b') ← ty g
          same s!"an argument of {f}" a' (a.subst σ); same s!"an argument of {f}" b' (b.subst σ)
        -- at these arguments, each diagram in its ends has its edges between its vertices (a
        -- symbol's ends are as declared, and may hold an edge through a definition taking it)
        unless obs.isEmpty && ars.isEmpty do obj (src.subst σ); obj (tgt.subst σ)
        Pure.pure (src.subst σ, tgt.subst σ)
      | some (.home obs fixed src tgt) => do
        unless args.length == obs.length + fixed.length do fail s!"{f} has {args.length} arguments"
        let σ := obs.zip (args.take obs.length)
        (args.take obs.length).forM obj
        for (x, y) in (args.drop obs.length).zip fixed do
          -- compared as written: a variable of a pattern there would be every model
          unless (← ops.resolve x) == y do
            fail s!"{f} holds only at the symbols of its sketch, here at {x.show} for {y.show}"
        unless obs.isEmpty do obj (src.subst σ); obj (tgt.subst σ)
        Pure.pure (src.subst σ, tgt.subst σ)
      | some (.fold d) | some (.foldC d) | some (.ufold d) => do
        let kind := sigs.lookup f
        let n := d.params.length
        let pars := args.take n
        let extra := match kind with | some (.fold _) => 1 | _ => 2
        let (fixed, legs) := ((args.drop n).take extra, args.drop (n + extra))
        let data := d.obAt pars
        unless legs.length == d.ctors.length do fail s!"{f} has {legs.length} legs"
        let (src, carrier, tgt, legSrc) ← match kind, fixed with
          | some (.fold _), [r] => Pure.pure (data, r, r, fun (x : E) => x)
          | some (.foldC _), [cx, r] => Pure.pure (E.prod cx data, r, r, fun (x : E) => E.prod cx x)
          | some (.ufold _), [p, b] => Pure.pure (E.prod data p, E.exp p b, b, fun (x : E) => E.prod x p)
          | _, _ => fail s!"{f} has the wrong arguments"
        for ((_, s), g) in d.ctors.zip legs do
          let (a, b) ← ty g
          same s!"a leg of {f}" a (legSrc (s.ob carrier pars)); same s!"a leg of {f}" b tgt
        Pure.pure (src, tgt)
      | some (.map d) | some (.mapC d) => do
        let n := d.params.length
        let contextual := match sigs.lookup f with | some (.mapC _) => true | _ => false
        let (xs, ys) := (args.take n, (args.drop n).take n)
        let cx := if contextual then (args.drop (2 * n)).head? else none
        let fs := args.drop (2 * n + if contextual then 1 else 0)
        for ((x, y), g) in (xs.zip ys).zip fs do
          let (a, b) ← ty g
          same s!"an arrow of {f}" a (match cx with | some c => E.prod c x | none => x); same s!"an arrow of {f}" b y
        Pure.pure ((match cx with | some c => E.prod c (d.obAt xs) | none => d.obAt xs), d.obAt ys)
      | some (.leg d i) | some (.coleg d i) => do
        let [dia] := args | fail s!"{f} has {args.length} arguments"
        let vs ← diagramIn d dia
        let v := vs.getD i .one
        match sigs.lookup f with
        | some (.leg ..) => Pure.pure (.app "Lim" [dia], v)
        | _ => Pure.pure (v, .app "Colim" [dia])
      | some (.med d) | some (.comed d) | some (.comedC d) => do
        let kind := sigs.lookup f
        let (dia, cx, gs) ← match kind, args with
          | some (.comedC _), dia :: cx :: gs => Pure.pure (dia, some cx, gs)
          | some (.comedC _), _ => fail s!"{f} has {args.length} arguments"
          | _, dia :: gs => Pure.pure (dia, none, gs)
          | _, [] => fail s!"{f} has no arguments"
        let vs ← diagramIn d dia
        unless gs.length == vs.length do fail s!"{f} has {gs.length} legs"
        let tys ← gs.mapM ty
        match kind with
        | some (.med _) => do
          let x := (tys.headD (.one, .one)).1
          for ((a, b), v) in tys.zip vs do
            same s!"a leg's source of {f}" a x; same s!"a leg of {f}" b v
          Pure.pure (x, .app "Lim" [dia])
        | _ => do
          let c := (tys.headD (.one, .one)).2
          for ((a, b), v) in tys.zip vs do
            same s!"a leg's target of {f}" b c
            same s!"a leg of {f}" a (match cx with | some e => E.prod e v | none => v)
          Pure.pure ((match cx with | some e => E.prod e (.app "Colim" [dia]) | none => .app "Colim" [dia]), c)
      | some .split => do
        let [g, t] := args | fail s!"Split has {args.length} arguments"
        let (a, b) ← ty g
        let part (i : Nat) (d : E) : m Unit := do
          let vs ← diagramIn splitShape d
          let some (_, es) := splitShape.args? (← ops.resolve d) | fail "a part of a split is not a pullback"
          same "a part's tested arrow" (es.getD 0 .one) g
          same "a part's object" (vs.getD 0 .one) b
          same "a part's source" (vs.getD 1 .one) a
          -- the part's second edge is the injection at its alternative
          let inj ← match ← ops.resolve b, i with
            | .app "Bool" [], 0 => Pure.pure (E.app "Fls" [])
            | .app "Bool" [], _ => Pure.pure (E.app "Tru" [])
            | .app "Sum" [y0, y1], 0 => Pure.pure (E.app "Inl" [y0, y1])
            | .app "Sum" [y0, y1], _ => Pure.pure (E.app "Inr" [y0, y1])
            | b', _ => fail s!"a split of an arrow into {b'.show}"
          same "a part's injection" (es.getD 1 .one) inj
        match ← ops.resolve t with
        | .app "Sum" [.app "Lim" [d0], .app "Lim" [d1]] => do part 0 d0; part 1 d1; Pure.pure (a, t)
        | t' => fail s!"a split into {t'.show}"
      | some (.dia _) => fail s!"{f} is an object, not an arrow"
      | some (.foldM sk tname pix six) => do
        let [k] := args | fail s!"{f} has {args.length} arguments"
        let (ks, objs) ← E.modelWith ops sigs ty k
        unless ks == sk do fail s!"{f} is at a model of {ks}, not of {sk}"
        Pure.pure (.app tname (pix.map fun i => objs.getD i .one), objs.getD six .one)
      | some (.model ..) | some (.reduct ..) => fail s!"{f} is a model, not an arrow"
      | none => fail s!"{f} is not an arrow the recipe types"
where
  clip (e : E) : String := String.ofList (e.show.toList.take 160)

/-- The type of an emitted arrow, closed but for the arrow variables typed by `vars`. -/
def E.typeIn (sigs : List (String × Sig)) (vars : List (String × E × E)) (e : E) : Except String (E × E) :=
  e.typeWith ⟨fun what a b => unless a == b do throw s!"{what}: {a.show} is not {b.show}",
      fun x => match vars.lookup x with
        | some t => Pure.pure t
        | none => throw s!"the arrow variable {x} has no type",
      Pure.pure, throw "an object must be known here"⟩ sigs

/-- The arrow has the type given, or the reason it does not. -/
def checkType (sigs : List (String × Sig)) (vars : List (String × E × E)) (e src tgt : E) : Except String Unit := do
  let (a, b) ← e.typeIn sigs vars
  unless a == src && b == tgt do
    throw s!"ill-typed emission: {String.ofList (e.show.toList.take 200)} goes from {a.show} to {b.show}, declared from {src.show} to {tgt.show}"

/-- What the recipe gives a definition, over its object variables and the symbols of its
sketch (its own symbols only, when it is law-dependent): for a fold, its computation rules; otherwise its unfolding after a head. A definition in
a context is the base arrow from the pair; one into an exponential is uncurried. A definition
over a sketch with arrow symbols also has its form at a model in a context: at a pair of the
context and a value, the definition at the images there. -/
def defCmds (c : Checked) (sigs : List (String × Sig)) (sk : Sketch) (d : Def) : Except String (List String) := do
  let sc := defScope c sk d
  let home := c.lawDependent sk d
  let vars ← if home then pure [] else sk.ars.mapM fun (s, a, b) => do pure (schematicAr s, ← obE sc a, ← obE sc b)
  let typed (e src tgt : E) : Except String E := do checkType sigs vars e src tgt; pure e
  let name := defName sk.name d.name
  let (obs, ars, fixed) ← if home then do
      pure (d.vars.map schematicVar, [],
        (← sk.obs.mapM sc.ob).map ((·, "Ob")) ++ (← sk.ars.mapM fun (s, _) => sc.ar s).map fun (e, _) => (e, "Arr"))
    else pure (d.vars.map schematicVar ++ sk.obs.map schematicOb, sk.ars.map fun (s, _) => schematicAr s, [])
  let t := E.app name ((obs ++ ars).map .var ++ fixed.map (·.1))
  let declare (src tgt : E) := arrowCmds name obs ars src tgt fixed
  let (srcE, tgtE) := (← obE sc d.src, ← obE sc d.tgt)
  -- Not at a model in a context when a diagram or a split is in it: its edges would be at a stage.
  let staged := d.holdsDiagram
  let runAt : List String :=
    if ars.isEmpty || !d.ctx.isUnit || d.tgt.hasExp || staged then []
    else
      let g := E.var "g"
      let r := E.app (runAtName sk.name d.name) (g :: (obs ++ ars).map .var)
      arrowCmds (runAtName sk.name d.name) ("g" :: obs) ars (.prod g srcE) tgtE
        ++ [rewriteCmd s!"run-{name}" (.ap r (.pair (.var "env") (.var "v")))
              (.ap (.app name (obs.map .var ++ ars.map fun a => .atE (.var a) (.var "env"))) (.var "v"))]
  let cxE ← obE sc d.ctx
  if !d.ctx.isUnit then
    return declare (.prod cxE srcE) tgtE
      ++ [rewriteCmd s!"def-{name}" (.ap t (.var "v")) (.ap (← typed (← emit sc (← sc.cx d.ctx) d.body).norm (.prod cxE srcE) tgtE) (.var "v"))]
  match d.tgt with
  | .exp p b =>
    let (pE, bE) := (← obE sc p, ← obE sc b)
    let typed' := declare (.prod srcE pE) bE
    match d.body with
    | .fold o a _ legs =>
      let (data, pars) ← foldedData sc o a
      let legs ← legs.mapM fun (_, f) => E.norm <$> unc sc f
      let _ ← typed (.app data.ufoldName (pars ++ pE :: bE :: legs)) (.prod srcE pE) bE
      pure (typed' ++ data.ufoldRules name pars t pE bE legs)
    | body => pure (typed' ++ [rewriteCmd s!"def-{name}" (.ap t (.var "v")) (.ap (← typed (← unc sc body).norm (.prod srcE pE) bE) (.var "v"))])
  | _ =>
    let typed' := declare srcE tgtE ++ runAt
    match d.body with
    | .fold o a _ legs =>
      let (data, pars) ← foldedData sc o a
      let legs ← legs.mapM fun (_, f) => E.norm <$> base sc f
      let _ ← typed (data.foldAt pars tgtE legs) srcE tgtE
      pure (typed' ++ data.foldRules name pars t tgtE legs)
    | body => pure (typed' ++ [rewriteCmd s!"def-{name}" (.ap t (.var "v")) (.ap (← typed (← base sc body).norm srcE tgtE) (.var "v"))])

/-- A theorem holds at every model of its sketch when the sketch states no law and has no
host: its rule then has the sketch's symbols as variables. -/
def Sketch.isFree (sk : Sketch) : Bool := sk.laws.isEmpty && sk.host.isNone

/-- The two sides of an equation as the prover compares them, with their common source: an
equation into an exponential is compared uncurried. Each side is typed. -/
def sidesE (sigs : List (String × Sig)) (sc : Scope) (src tgt : Ty) (l r : Tm Ty) : Except String (E × E × E) := do
  let vars ← sc.sk.ars.mapM fun (s, a, b) => do pure ((← sc.ar s).1.show, ← obE sc a, ← obE sc b)
  -- In a file with free models an equation into an exponential is posed curried, as the prelude
  -- compares it uncurried: so that a side out of a free model is a fold and its homomorphisms apply.
  let (srcE, tgtE, l, r) ← match tgt with
    | .exp p b =>
      if sc.c.structural then pure (← obE sc src, ← obE sc tgt, (← base sc l).norm, (← base sc r).norm)
      else pure (E.prod (← obE sc src) (← obE sc p), ← obE sc b, (← unc sc l).norm, (← unc sc r).norm)
    | _ => pure (← obE sc src, ← obE sc tgt, (← base sc l).norm, (← base sc r).norm)
  checkType sigs vars l srcE tgtE
  checkType sigs vars r srcE tgtE
  pure (srcE, l, r)

/-- An equation of the sketch as rules: left to right, and right to left if asked. Its object
variables are variables; so are the symbols of a sketch with no law and no host, each arrow
symbol with its type. -/
def lawCmds (c : Checked) (sigs : List (String × Sig)) (sk : Sketch) (l : Law) (mode : RuleMode) :
    Except String (List String) := do
  let sc := if sk.isFree then Scope.schematic c sk else Scope.constants c sk false
  let name := if sk.name.isEmpty then mangle l.name else s!"{mangle sk.name}.{mangle l.name}"
  let (src, lhs, rhs) ← sidesE sigs sc l.src l.tgt l.lhs l.rhs
  let typed ← sk.ars.mapM fun (s, a, b) => do pure (E.ty (← sc.ar s).1 (← obE sc a) (← obE sc b))
  let tgtE ← match l.tgt with
    | .exp _ b => if c.structural then obE sc l.tgt else obE sc b
    | t => obE sc t
  -- A rule at every model of a free sketch is used only where there is a model: each arrow
  -- symbol the left side does not match is asked to be a base arrow of its type there.
  let rule (name : String) (lhs rhs : E) := (equationRule name src tgtE lhs rhs typed).toList
  pure (match mode with
    | .norule => []
    | .forward => rule name lhs rhs
    | .both => rule name lhs rhs ++ rule (name ++ "-rev") rhs lhs)

/-- The fact that the cone or cocone of the mediating arrow `f` is admitted, for the guarded rules of
its shape: in the constants of a sketch a ground fact; over a free sketch (`sc` schematic) a rule
at every model, each symbol it mentions typed as in a theorem's rule, and those in its diagram
arrows of the base. -/
def guardCmd (sigs : List (String × Sig)) (sc : Scope) (f : Tm Ty) : Except String String := do
  let .mediate _ _ _ cxTy _ _ _ := f
    | throw "not a mediating arrow"
  let cx ← sc.cx cxTy
  let m ← emit sc cx f
  let m := m.norm
  let vars ← sc.sk.ars.mapM fun (s, a, b) => do pure ((← sc.ar s).1.show, ← obE sc a, ← obE sc b)
  let _ ← m.typeIn sigs vars
  let .app head args := m
    | throw "a mediating arrow emitted as a variable"
  let rel := if head.startsWith "Med." then "Cone." ++ (head.drop 4).toString
    else if head.startsWith "CoMedC." then "CoconeC." ++ (head.drop 7).toString
    else if head.startsWith "CoMed." then "Cocone." ++ (head.drop 6).toString
    else ""
  if rel.isEmpty then throw s!"{head} is not a mediating arrow of a diagram with edges"
  let fact := E.app rel args
  -- A ground cone is a fact; one with variables (a sketch's symbols at every model, a
  -- definition's object variables at every instance) a rule matching its mediating arrow.
  if m.vars.isEmpty then return fact.show
  let dia := (args.headD (.var "")).vars
  let typing ← sc.sk.ars.filterMapM fun (s, a, b) => do
    let x := (← sc.ar s).1
    match x with
    | .var v => if m.vars.contains v then pure (some (E.ty x (← obE sc a) (← obE sc b) :: if dia.contains v then [.pure x] else [])) else pure none
    | _ => pure none
  let premises := E.eq (.var "m__") m :: typing.flatten
  pure (ruleCmd s!"guard-{hash (premises.map E.show ++ [fact.show])}" "typing" premises [fact])

/-- The fixed schedule: the rounds of the search, each ending when the statement is derived. -/
def rounds : Nat := 12

def round (tick : Bool) : String :=
  let done := ":until (= $lhs $rhs)"
  s!"(seq (saturate typing) (repeat 3 (seq (saturate fixp) (saturate simp) (run ev {done}))) (run lemmas {done}) (saturate fixp) (saturate typing) (repeat 2 (run goal {done})){if tick then s!" (run tick {done})" else ""})"

/-- The statement to prove, its two sides given, after the commands that set it up; the
schedule, each round its own command followed by a line of progress (the size of `Tick`); and
what is read back: the round reached, whether the statement was derived, and the size of every
table before and after one more round. egglog prints a command's output as soon as the command
ends only when it reads the program from its standard input, so that a run killed at its limit
has printed one line for each round it finished. -/
def goalCmds (setup : List String) (lhs rhs : E) (root : Bool := false) : List String :=
  setup ++ [s!"(let $lhs {lhs.show})", s!"(let $rhs {rhs.show})",
    "(Stmt $lhs $rhs)", "(Ask $lhs $rhs)"] ++ (if root then ["(Root $lhs $rhs)"] else []) ++ ["(Tick (Z))"]
    ++ (List.replicate rounds [s!"(run-schedule {round true})", "(print-size Tick)"]).flatten
    ++ ["(run-schedule (run verdict))",
    "(print-size Tick)", "(print-size Proved)", "(print-size)",
    s!"(run-schedule {round false})", "(print-size)"]

/-- The constants for the object variables of a statement. -/
def varCmds (l : Law) : List String := l.vars.map fun x => constructorCmd ("V." ++ mangle x) [] "Ob"

/-! ## Induction -/

/-- A component of a record, by its path of labels, with the object there. -/
partial def Ty.leaves : Ty → List (List Name × Ty)
  | .row .record fields => fields.flatMap fun (l, a) => (Ty.leaves a).map fun (p, b) => (l :: p, b)
  | a => [([], a)]

/-- The data type at a component: one of the file at objects, or one of the sketch. -/
def dataAt (sc : Scope) : Ty → Option (Except String (EData × List E))
  | a@(.app t _) => if (sc.c.datas.find? (·.name == t)).isSome then some (foldedData sc t a) else none
  | a@(.sym o) => if (sc.sk.dataOf o).isSome then some (foldedData sc o a) else none
  | _ => none

/-- The object with the component at the path replaced, and an arrow into the object from it
that is the identity elsewhere and the given arrow, from the replacement, at the path. -/
partial def replaceAt (sc : Scope) (a : Ty) (path : List Name) (by_ : E) (into : E) : Except String (E × E) :=
  match path, a with
  | [], _ => pure (by_, into)
  | l :: rest, .row .record row => do
    let objs ← row.mapM fun (k, b) => do
      if k == l then pure (← replaceAt sc b rest by_ into) else do let o ← obE sc b; pure (o, .idA o)
    let src := prodE (objs.map (·.1))
    let legs := (List.range objs.length).map fun i => .app "Comp" [projE (objs.map (·.1)) i, (objs.getD i (.one, .one)).2]
    pure (src, coneE src legs)
  | _, _ => throw "a path into an object that is not a record"

/-- An induction step: the statement after one constructor at one component, proved over a
generated sketch: an opaque stage, one symbol from it into each field, and as its one law the
statement at each field that is the data type itself, every other component and the stage free,
as rules both ways (each direction that is a rule), and as a fact at the generic element of
its source: both sides there are equal, which asks for them, so that the law meets the terms the
step unfolds to, and holds where neither direction is a rule. -/
structure Step where
  ctor : Name
  setup : List String
  lhs : E
  rhs : E
  /-- The step's source, and the typing of its symbols. -/
  src : E
  sigs : List (String × Sig)

def inductionSteps (sc : Scope) (name : String) (srcTy : Ty) (tgt : E) (path : List Name) (l r : E)
    (d : EData) (pars : List E) : Except String (List Step) := do
  d.ctors.mapM fun (c, shape) => do
    let stage := s!"G.{name}.{mangle c}"
    -- A constructor from the unit is the head from the unit; a unit field of a record is a
    -- symbol into the unit like any other field.
    let leaves := match shape with
      | .unit => []
      | _ => shape.leaves (d.obAt pars) pars "v"
    let symbol (leaf : String) := s!"F.{name}.{mangle c}.{leaf}"
    -- A field into a record is the pair of a symbol into each component: an arrow into a record
    -- is the cone of its legs, which the prover sees only for a cone.
    let rec parts (leaf : String) : E → List (String × E)
      | .app "Prod" [a, b] => parts (leaf ++ "1") a ++ parts (leaf ++ "2") b
      | o => [(leaf, o)]
    let rec arrowOf (leaf : String) : E → E
      | .app "Prod" [a, b] => .pair (arrowOf (leaf ++ "1") a) (arrowOf (leaf ++ "2") b)
      | _ => .app (symbol leaf) []
    let obOf (leaf : String) : E := ((leaves.find? (·.1 == leaf)).map (·.2.1)).getD .one
    let components := leaves.flatMap fun (leaf, ob, self) => if self then [(leaf, ob)] else parts leaf ob
    let gE := if leaves.isEmpty then E.one else .app stage []
    let headC := if leaves.isEmpty then d.ctorAt pars c
      else .app "Comp" [shape.patWith (fun leaf =>
        if ((leaves.find? (·.1 == leaf)).map (·.2.2)).getD false then .app (symbol leaf) [] else arrowOf leaf (obOf leaf)) "v",
        d.ctorAt pars c]
    let (stepSrc, head) ← replaceAt sc srcTy path gE headC
    let symbols := (if leaves.isEmpty then [] else [constructorCmd stage [] "Ob"])
      ++ components.flatMap fun (leaf, ob) => arrowCmds (symbol leaf) [] [] gE ob
    let hyps ← (leaves.filter (·.2.2)).flatMapM fun (leaf, _, _) => do
      let (subSrc, sub) ← replaceAt sc srcTy path gE (.app (symbol leaf) [])
      let ih (dir : String) (a b : E) := (equationRule s!"IH-{leaf}-{dir}" subSrc tgt (.app "Comp" [sub, a]) (.app "Comp" [sub, b])).toList
      let generic := E.ap sub (.idA subSrc)
      pure (ih "l" l r ++ ih "r" r l
        ++ [(E.union (.ev l generic) (.ev r generic)).show, (E.app "Var" [.idA subSrc]).show])
    pure ⟨c, symbols ++ hyps, .app "Comp" [head, l], .app "Comp" [head, r], stepSrc,
      components.map fun (leaf, ob) => (symbol leaf, Sig.arrow [] [] gE ob)⟩

end Lawvere.Lang
