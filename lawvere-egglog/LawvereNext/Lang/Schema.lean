import LawvereNext.Lang.Formal
import LawvereNext.Lang.Emit

/-!
# The formal kernel's prover input: rules as data, one printer

What egglog receives for a file of the formal kernel, built as data and written by one printer:

- the core, the same for every file: categories and given functors (sorts, models) with their action
  on composites and identities, typing, and the category of every object;
- the schema, once for each adjunction the file uses: each record and variant shape, each free functor
  (whose unit is the identity). Four rules, from one description of the adjunction: compute, fuse,
  identity, extensionality by demand; and the former's action on arrows as a definition;
- from each sketch: its sorts as given functors, its arrow symbols at every model with their squares
  along homomorphisms, its laws as rules at any arrows into their source;
- from each admitted model: its images at every model and the strict equations of its sorts; from each
  proved equation between functors, a union of the two functor terms; from each proved theorem between
  arrows, a rule at every object of its context.

Arrows are closed, composed in chains nested to the right, every arrow also the chain that ends in an
identity. Every rule is typed
before it is printed: the sort of every term and the category of every object and arrow, a variable's
category fixed by its uses and by the `In` premises that guard it.
-/

namespace Lawvere.Lang.Formal

open Lawvere.Lang

/-! ## Rules as data -/

inductive Term where
  | v (n : String)
  | c (f : String) (args : List Term)
deriving Inhabited, BEq

partial def Term.show : Term → String
  | .v n => n
  | .c f [] => s!"({f})"
  | .c f args => "(" ++ " ".intercalate (f :: args.map Term.show) ++ ")"

partial def Term.vars : Term → List String
  | .v n => [n]
  | .c _ args => (args.flatMap Term.vars).eraseDups

/-- A premise: an equation between terms, or a row of a relation. -/
inductive Fact where
  | eq (a b : Term)
  | rel (r : String) (args : List Term)

/-- An action: a union, a row of a relation, or a term made. -/
inductive Act where
  | union (a b : Term)
  | rel (r : String) (args : List Term)
  | make (t : Term)

structure Rule where
  name : String
  ruleset : String
  premises : List Fact
  actions : List Act

/-- A command of egglog. `schedule` is a schedule of rulesets, the only text not built from terms. -/
inductive Cmd where
  | sort (n : String)
  | ctor (n : String) (args : List String) (res : String)
  | relation (n : String) (args : List String)
  | ruleset (n : String)
  | rule (r : Rule)
  | fact (a : Act)
  | letT (n : String) (t : Term)
  | schedule (s : String)
  | printSize (table : Option String)
  | comment (s : String)

def Fact.show : Fact → String
  | .eq a b => s!"(= {a.show} {b.show})"
  | .rel r args => "(" ++ " ".intercalate (r :: args.map Term.show) ++ ")"

def Act.show : Act → String
  | .union a b => s!"(union {a.show} {b.show})"
  | .rel r args => "(" ++ " ".intercalate (r :: args.map Term.show) ++ ")"
  | .make t => t.show

def quote (s : String) : String := "\"" ++ s ++ "\""

/-- The one printer. -/
def Cmd.show : Cmd → String
  | .sort n => s!"(sort {n})"
  | .ctor n args res => s!"(constructor {n} ({" ".intercalate args}) {res})"
  | .relation n args => s!"(relation {n} ({" ".intercalate args}))"
  | .ruleset n => s!"(ruleset {n})"
  | .rule r => s!"(rule ({" ".intercalate (r.premises.map Fact.show)}) ({" ".intercalate (r.actions.map Act.show)}) :ruleset {r.ruleset} :name {quote r.name})"
  | .fact a => a.show
  | .letT n t => s!"(let {n} {t.show})"
  | .schedule s => s!"(run-schedule {s})"
  | .printSize none => "(print-size)"
  | .printSize (some t) => s!"(print-size {t})"
  | .comment s => "; " ++ s

/-- A rewrite, as a rule: the term `l` is also `r`. -/
def rewrite (name ruleset : String) (l r : Term) (extra : List Fact := []) : Rule :=
  { name, ruleset, premises := .eq (.v "e__") l :: extra, actions := [.union (.v "e__") r] }

/-! ## Names of egglog -/

def tag (parts : List String) : String := ".".intercalate (parts.map mangle)

def catSuffix : Cat → String
  | .base => "Base"
  | .models s => mangle s

def catName (c : Cat) : String := "Cat." ++ catSuffix c

def catT (c : Cat) : Term := .c (catName c) []
def genericName (c : Cat) : String := "G." ++ catSuffix c
def genericT (c : Cat) : Term := .c (genericName c) []
def idFName (c : Cat) : String := "IdF." ++ catSuffix c
def legName (sk s : Name) : String := "L." ++ tag [sk, s]
def modelC (m : Name) : String := "M." ++ mangle m
def symC (sk s : Name) : String := "A." ++ tag [sk, s]
def freeObName (sk p : Name) : String := "F." ++ tag [sk, p]
def liftName (sk p : Name) : String := "Lift." ++ tag [sk, p]
def fmapName (sk p : Name) : String := "FMap." ++ tag [sk, p]

/-- A record or a variant shape: its kind and its labels in canonical order. -/
abbrev Shape := Former × List Name

def Shape.stem (s : Shape) : String :=
  (match s.1 with | .record => "R" | .variant => "V") ++ String.join (s.2.map fun l => "." ++ mangle l)

def Shape.obName (s : Shape) : String := s.stem
def Shape.cellName (s : Shape) (i : Nat) : String := s!"P{i}." ++ s.stem
def Shape.medName (s : Shape) : String := "Med." ++ s.stem
def Shape.mapName (s : Shape) : String := "Map." ++ s.stem

def apA (f : Term) (h : Term) : Term := .c "Ap" [f, h]
def apO (f : Term) (o : Term) : Term := .c "ApO" [f, o]
def idT (o : Term) : Term := .c "Id" [o]
def fun0 (n : String) : Term := .c n []

/-- `a` then `b`, nested to the right, without identities. -/
partial def mkComp (a b : Term) : Term :=
  match a, b with
  | .c "Id" _, b => b
  | a, .c "Id" _ => a
  | .c "Comp" [x, y], b => .c "Comp" [x, mkComp y b]
  | a, b => .c "Comp" [a, b]

/-- The chain of `t`, then the variable `r`, the rest: the form every rule is written in. -/
partial def withRest (t : Term) (r : Term := .v "r") : Term :=
  match t with
  | .c "Comp" [x, y] => .c "Comp" [x, withRest y r]
  | .c "Id" _ => r
  | t => .c "Comp" [t, r]

/-! ## Typing rules: sorts and categories -/

/-- A category in a signature: one of the file, or a variable of the signature. -/
inductive CatS where
  | k (c : Cat)
  | v (i : Nat)
deriving BEq, Inhabited

/-- The type of a term: an object or an arrow of a category, a functor, a category, a numeral of the
schedule. -/
inductive TyS where
  | ob (c : CatS)
  | arr (c : CatS)
  | fn (d c : CatS)
  | cat (c : CatS)
  | nat
deriving BEq, Inhabited

def TyS.sort : TyS → String
  | .ob _ => "Ob"
  | .arr _ => "Arr"
  | .fn .. => "Fun"
  | .cat _ => "Cat"
  | .nat => "Nat"

/-- A signature: the types of the arguments and of the result, over category variables. -/
structure TSig where
  args : List TyS
  res : TyS

/-- The signatures of a theory, constructors and relations (result ignored) alike. -/
abbrev TSigs := List (String × TSig)

structure TState where
  next : Nat := 0
  solved : List (Nat × CatS) := []
  vars : List (String × TyS) := []

abbrev TM := StateT TState (Except String)

partial def walk (c : CatS) : TM CatS := do
  match c with
  | .v i => match (← get).solved.lookup i with
    | some d => walk d
    | none => pure c
  | c => pure c

def unifyC (a b : CatS) : TM Unit := do
  let (a, b) := (← walk a, ← walk b)
  match a, b with
  | .k x, .k y => unless x == y do throw s!"{x.show} is not {y.show}"
  | .v i, .v j => unless i == j do modify fun s => { s with solved := (i, .v j) :: s.solved }
  | .v i, c | c, .v i => modify fun s => { s with solved := (i, c) :: s.solved }

def unifyT (a b : TyS) : TM Unit := do
  match a, b with
  | .ob x, .ob y | .arr x, .arr y | .cat x, .cat y => unifyC x y
  | .fn d c, .fn d' c' => do unifyC d d'; unifyC c c'
  | .nat, .nat => pure ()
  | a, b => throw s!"a term of sort {a.sort} where one of sort {b.sort} is wanted"

/-- The signature with its category variables fresh. -/
def instantiate (s : TSig) : TM TSig := do
  let first := (← get).next
  modify fun st => { st with next := st.next + 16 }
  let shiftC : CatS → CatS | .v i => .v (first + i) | c => c
  let shift : TyS → TyS
    | .ob c => .ob (shiftC c) | .arr c => .arr (shiftC c) | .fn d c => .fn (shiftC d) (shiftC c) | .cat c => .cat (shiftC c) | .nat => .nat
  pure ⟨s.args.map shift, shift s.res⟩

def freshT (sort : TyS) : TM TyS := do
  let i := (← get).next
  modify fun st => { st with next := st.next + 1 }
  let t : TyS := match sort with
    | .ob _ => .ob (.v i) | .arr _ => .arr (.v i) | .fn .. => .fn (.v i) (.v (i + 1000000)) | .cat _ => .cat (.v i) | .nat => .nat
  pure t

partial def typeTerm (sigs : TSigs) : Term → TM TyS
  | .v n => do
    match (← get).vars.lookup n with
    | some t => pure t
    | none =>
      -- a variable's type is fixed by its first use, here a fresh one of each sort is tried
      throw s!"the variable {n} is used before its sort is known"
  | .c f args => do
    let some s := sigs.lookup f
      | throw s!"no constructor {f}"
    let s ← instantiate s
    unless s.args.length == args.length do throw s!"{f} takes {s.args.length} arguments, given {args.length}"
    for (a, want) in args.zip s.args do checkTerm sigs a want
    pure s.res
where
  checkTerm (sigs : TSigs) (t : Term) (want : TyS) : TM Unit := do
    match t with
    | .v n => match (← get).vars.lookup n with
      | some have_ => unifyT have_ want
      | none => do
        let fresh ← freshT want
        unifyT fresh want
        modify fun st => { st with vars := (n, fresh) :: st.vars }
    | t => unifyT (← typeTerm sigs t) want

def checkTermAt (sigs : TSigs) (t : Term) (want : TyS) : TM Unit := typeTerm.checkTerm sigs t want

/-- Type a term whose sort is not given: a variable alone takes the type it already has. -/
def typeAny (sigs : TSigs) (t : Term) : TM TyS := do
  match t with
  | .v n => match (← get).vars.lookup n with
    | some ty => pure ty
    | none => throw s!"the variable {n} is used alone before its sort is known"
  | t => typeTerm sigs t

def tyFact (sigs : TSigs) : Fact → TM Unit
  | .eq (.v n) b => do
    match (← get).vars.lookup n with
    | some ty => checkTermAt sigs b ty
    | none => do
      let ty ← typeAny sigs b
      modify fun st => { st with vars := (n, ty) :: st.vars }
  | .eq a b => do let ty ← typeAny sigs a; checkTermAt sigs b ty
  | .rel r args => do
    let some s := sigs.lookup r
      | throw s!"no relation {r}"
    let s ← instantiate s
    unless s.args.length == args.length do throw s!"{r} takes {s.args.length} columns, given {args.length}"
    for (a, want) in args.zip s.args do checkTermAt sigs a want

def typeAct (sigs : TSigs) : Act → TM Unit
  | .union a b => do let ty ← typeAny sigs a; checkTermAt sigs b ty
  | .rel r args => tyFact sigs (.rel r args)
  | .make t => discard (typeAny sigs t)

/-- A rule typed: premises in order bind its variables, the actions use only those. -/
def tyRule (sigs : TSigs) (r : Rule) : Except String Unit :=
  (do
    for p in r.premises do tyFact sigs p
    for a in r.actions do typeAct sigs a).run' {}

/-- The commands, each rule and fact typed: an ill-typed one is an emitter fault, reported. -/
def typeCmds (sigs : TSigs) (cmds : List Cmd) : Except String Unit := do
  -- a statement's sides, bound by `let`, are the only names shared between commands
  let mut globals : List (String × TyS) := []
  for cmd in cmds do
    match cmd with
    | .rule r => (tyRule sigs r).mapError fun e => s!"the rule {r.name} is ill typed: {e}"
    | .fact a => (typeAct sigs a |>.run' { vars := globals }).mapError fun e => s!"the fact {a.show} is ill typed: {e}"
    | .letT n t =>
      let ty ← (typeAny sigs t |>.run' { vars := globals }).mapError fun e => s!"{n} is ill typed: {e}"
      globals := (n, ty) :: globals
    | _ => pure ()

/-! ## The theory being built -/

/-- Commands, in order, with the signatures of what they declare and the shapes the terms use. -/
structure Theory where
  decls : List Cmd := []
  sigs : TSigs := []
  rules : List Cmd := []
  shapes : List Shape := []
  frees : List (Name × Name) := []

abbrev EM := StateT Theory (Except String)

def declare (n : String) (sig : TSig) : EM Unit := do
  if ((← get).sigs.lookup n).isSome then return
  let sort := sig.res.sort
  modify fun t => { t with decls := t.decls ++ [.ctor n (sig.args.map TyS.sort) sort], sigs := t.sigs ++ [(n, sig)] }

def declareRel (n : String) (args : List TyS) : EM Unit := do
  if ((← get).sigs.lookup n).isSome then return
  modify fun t => { t with decls := t.decls ++ [.relation n (args.map TyS.sort)], sigs := t.sigs ++ [(n, ⟨args, .nat⟩)] }

def add (cmds : List Cmd) : EM Unit := modify fun t => { t with rules := t.rules ++ cmds }

def addRule (r : Rule) : EM Unit := add [.rule r]

def useShape (s : Shape) : EM Unit := modify fun t => if t.shapes.contains s then t else { t with shapes := t.shapes ++ [s] }

def useFree (sk p : Name) : EM Unit := modify fun t => if t.frees.contains (sk, p) then t else { t with frees := t.frees ++ [(sk, p)] }

def v (n : String) : Term := .v n

def baseC : CatS := .k .base
def obB : TyS := .ob baseC
def arrB : TyS := .arr baseC

def declareCat (c : Cat) : EM Unit := do
  if ((← get).sigs.lookup (catName c)).isSome then return
  declare (catName c) ⟨[], .cat (.k c)⟩
  declare (genericName c) ⟨[], .ob (.k c)⟩
  declare (idFName c) ⟨[], .fn (.k c) (.k c)⟩
  -- the identity functor of the category
  addRule (rewrite s!"{idFName c}-ob" "typing" (apO (fun0 (idFName c)) (v "a")) (v "a"))
  addRule (rewrite s!"{idFName c}-ar" "eq" (apA (fun0 (idFName c)) (v "f")) (v "f"))

/-- The core: the same for every file. -/
def coreDecls : List Cmd :=
  [.sort "Ob", .sort "Arr", .sort "Fun", .sort "Cat", .sort "Nat",
   .ctor "Z" [] "Nat", .ctor "S" ["Nat"] "Nat",
   .ctor "ApO" ["Fun", "Ob"] "Ob", .ctor "Id" ["Ob"] "Arr", .ctor "Comp" ["Arr", "Arr"] "Arr",
   .ctor "Ap" ["Fun", "Arr"] "Arr", .ctor "FComp" ["Fun", "Fun"] "Fun",
   .relation "Ty" ["Arr", "Ob", "Ob"], .relation "In" ["Ob", "Cat"], .relation "Demand" ["Arr"],
   .relation "Stmt" ["Arr", "Arr"], .relation "Proved" [], .relation "Tick" ["Nat"], .relation "Marked" [],
   .ruleset "typing", .ruleset "eq", .ruleset "verdict", .ruleset "tick", .ruleset "marker"]

def coreSigs : TSigs :=
  let a := CatS.v 0
  let b := CatS.v 1
  let c := CatS.v 2
  [("Z", ⟨[], .nat⟩), ("S", ⟨[.nat], .nat⟩),
   ("ApO", ⟨[.fn a b, .ob a], .ob b⟩), ("Id", ⟨[.ob a], .arr a⟩), ("Comp", ⟨[.arr a, .arr a], .arr a⟩),
   ("Ap", ⟨[.fn a b, .arr a], .arr b⟩), ("FComp", ⟨[.fn a b, .fn b c], .fn a c⟩),
   ("Ty", ⟨[.arr a, .ob a, .ob a], .nat⟩), ("In", ⟨[.ob a, .cat a], .nat⟩), ("Demand", ⟨[.arr a], .nat⟩),
   ("Stmt", ⟨[.arr a, .arr a], .nat⟩), ("Proved", ⟨[], .nat⟩), ("Tick", ⟨[.nat], .nat⟩), ("Marked", ⟨[], .nat⟩)]


/-- The core's rules: typing of identities, composites and functors' actions; a functor applied to a
composite of functors is split only where its first step already exists, and a composite recognised
where it does, so that a union of functor terms makes no new objects; chains nested to the right; a
given functor's action on composites and identities in both directions. -/
def coreRules : List Rule :=
  [ { name := "ty-id", ruleset := "typing", premises := [.eq (v "e") (idT (v "a"))], actions := [.rel "Ty" [v "e", v "a", v "a"]] },
    { name := "ty-comp", ruleset := "typing", premises := [.eq (v "e") (.c "Comp" [v "f", v "g"]), .rel "Ty" [v "f", v "a", v "b"], .rel "Ty" [v "g", v "b", v "c"]],
      actions := [.rel "Ty" [v "e", v "a", v "c"]] },
    { name := "ty-apA", ruleset := "typing", premises := [.eq (v "e") (apA (v "F") (v "f")), .rel "Ty" [v "f", v "a", v "b"]],
      actions := [.rel "Ty" [v "e", apO (v "F") (v "a"), apO (v "F") (v "b")]] },
    { name := "split-ob", ruleset := "typing", premises := [.eq (v "x") (apO (.c "FComp" [v "F", v "G"]) (v "a")), .eq (v "m") (apO (v "F") (v "a"))],
      actions := [.union (v "x") (apO (v "G") (v "m"))] },
    { name := "join-ob", ruleset := "typing", premises := [.eq (v "o") (apO (v "G") (apO (v "F") (v "a"))), .eq (v "k") (.c "FComp" [v "F", v "G"])],
      actions := [.union (v "o") (apO (v "k") (v "a"))] },
    { name := "split-ar", ruleset := "eq", premises := [.eq (v "x") (apA (.c "FComp" [v "F", v "G"]) (v "f")), .eq (v "m") (apA (v "F") (v "f"))],
      actions := [.union (v "x") (apA (v "G") (v "m"))] },
    { name := "join-ar", ruleset := "eq", premises := [.eq (v "o") (apA (v "G") (apA (v "F") (v "f"))), .eq (v "k") (.c "FComp" [v "F", v "G"])],
      actions := [.union (v "o") (apA (v "k") (v "f"))] },
    rewrite "assoc" "eq" (.c "Comp" [.c "Comp" [v "f", v "g"], v "h"]) (.c "Comp" [v "f", .c "Comp" [v "g", v "h"]]),
    rewrite "id-l" "eq" (.c "Comp" [idT (v "a"), v "f"]) (v "f"),
    rewrite "id-r" "eq" (.c "Comp" [v "f", idT (v "a")]) (v "f"),
    { name := "chain", ruleset := "eq", premises := [.rel "Ty" [v "f", v "a", v "b"]], actions := [.union (v "f") (.c "Comp" [v "f", idT (v "b")])] },
    rewrite "ap-comp" "eq" (apA (v "F") (.c "Comp" [v "f", v "g"])) (.c "Comp" [apA (v "F") (v "f"), apA (v "F") (v "g")]),
    rewrite "ap-id" "eq" (apA (v "F") (idT (v "a"))) (idT (apO (v "F") (v "a"))),
    { name := "ap-merge", ruleset := "eq",
      premises := [.eq (v "e") (.c "Comp" [apA (v "F") (v "f"), .c "Comp" [apA (v "F") (v "g"), v "r"]]), .rel "Ty" [v "f", v "a", v "b"], .rel "Ty" [v "g", v "b", v "c"]],
      actions := [.union (v "e") (.c "Comp" [apA (v "F") (.c "Comp" [v "f", v "g"]), v "r"])] },
    { name := "demand-ap", ruleset := "eq", premises := [.rel "Demand" [v "e"], .eq (v "e") (apA (v "F") (v "h"))], actions := [.rel "Demand" [v "h"]] },
    { name := "verdict", ruleset := "verdict", premises := [.rel "Stmt" [v "l", v "r"], .eq (v "l") (v "r")], actions := [.rel "Proved" []] },
    { name := "tick", ruleset := "tick", premises := [.rel "Tick" [v "n"]], actions := [.rel "Tick" [.c "S" [v "n"]]] },
    -- run once, alone: it marks where the round that tests for saturation begins in egglog's report
    { name := "round-that-tests-saturation", ruleset := "marker", premises := [.rel "Tick" [v "n"]], actions := [.rel "Marked" []] } ]

/-! ## The schema: one adjunction, four rules -/

/-- An adjunction a former comes from: its side (a left former, as a variant or a free model, or a right
one, as a record), the object it builds from `n` objects, the other adjoint's legs (`none` the
identity), its cells (`none`: the unit is the identity, for a free functor), its mediator and its
action on arrows. -/
structure Adjunction where
  left : Bool
  obj : String
  legs : List (Option String)
  cells : List (Option String)
  mediator : String
  map : String
  /-- The category of the objects it builds, and that of the objects it takes. -/
  objCat : Cat
  argCat : Cat

def Adjunction.n (a : Adjunction) : Nat := a.legs.length

/-- The declarations and rules of one adjunction. -/
def Adjunction.rules (adj : Adjunction) : EM Unit := do
  let n := adj.n
  let idx := List.range n
  let os := idx.map fun i => v s!"o{i}"
  let ts := idx.map fun i => v s!"t{i}"
  let obj := Term.c adj.obj os
  let legOb (i : Nat) (x : Term) : Term := match adj.legs.getD i none with | some l => apO (fun0 l) x | none => x
  let legAr (i : Nat) (x : Term) : Term := match adj.legs.getD i none with | some l => apA (fun0 l) x | none => x
  let cell (i : Nat) (objs : List Term) : Term := match adj.cells.getD i none with
    | some c => .c c objs
    | none => idT (objs.getD i default)
  let med (parts : List Term) (end_ : Term) : Term := .c adj.mediator (parts ++ [end_])
  let seqL (first then_ : Term) : Term := if adj.left then mkComp first then_ else mkComp then_ first
  let oc : CatS := .k adj.objCat
  let ac : CatS := .k adj.argCat
  declare adj.obj ⟨idx.map (fun _ => .ob ac), .ob oc⟩
  declare adj.mediator ⟨idx.map (fun _ => .arr ac) ++ [.ob oc], .arr oc⟩
  declare adj.map ⟨idx.map (fun _ => .arr ac), .arr oc⟩
  for i in idx do
    if let some c := adj.cells.getD i none then
      declare c ⟨idx.map (fun _ => .ob ac), .arr ac⟩
      let ends := if adj.left then [v s!"o{i}", legOb i obj] else [legOb i obj, v s!"o{i}"]
      addRule { name := s!"{c}-ty", ruleset := "typing", premises := [.eq (v "e") (cell i os)], actions := [.rel "Ty" (v "e" :: ends)] }
    else
      -- the unit is the identity: the leg of the free object is the object it is free on
      addRule (rewrite s!"{adj.obj}-unit{i}" "typing" (legOb i obj) (os.getD i default))
  -- typing of the mediator: every part from (into) the one end it is given
  let parts := idx.map fun i => if adj.left then Fact.rel "Ty" [v s!"t{i}", v s!"o{i}", legOb i (v "p")] else Fact.rel "Ty" [v s!"t{i}", v "p", legOb i (v s!"o{i}")]
  -- (a leg's object at the end is made, so that the typing premise can be met)
  if adj.left && adj.legs.any Option.isSome then
    addRule { name := s!"{adj.mediator}-legs", ruleset := "typing", premises := [.eq (v "e") (med ts (v "p"))],
              actions := idx.filterMap fun i => match adj.legs.getD i none with | some _ => some (.make (legOb i (v "p"))) | none => none }
  addRule { name := s!"{adj.mediator}-ty", ruleset := "typing", premises := .eq (v "e") (med ts (v "p")) :: parts,
            actions := [.rel "Ty" (v "e" :: if adj.left then [obj, v "p"] else [v "p", obj])] }
  addRule { name := s!"{adj.obj}-in", ruleset := "typing", premises := .eq (v "x") obj :: os.map (fun o => .rel "In" [o, catT adj.argCat]),
            actions := [.rel "In" [v "x", catT adj.objCat]] }
  -- compute: a cell against the mediator is the mediator's part
  for i in idx do
    let redex := if adj.left then withRest (mkComp (cell i os) (legAr i (med ts (v "p"))))
      else withRest (mkComp (legAr i (med ts (v "p"))) (cell i os))
    addRule (rewrite s!"{adj.obj}-compute{i}" "eq" redex (withRest (ts.getD i default)))
  -- fuse: a left mediator takes in what follows it, a right one what precedes it
  if adj.left then
    let fused := med (idx.map fun i => mkComp (ts.getD i default) (legAr i (v "g"))) (v "q")
    addRule { name := s!"{adj.obj}-fuse", ruleset := "eq",
              premises := [.eq (v "e") (.c "Comp" [med ts (v "p"), .c "Comp" [v "g", v "r"]]), .rel "Ty" [v "g", v "p", v "q"]],
              actions := [.union (v "e") (.c "Comp" [fused, v "r"])] }
  else
    let fused := med (idx.map fun i => mkComp (legAr i (v "g")) (ts.getD i default)) (v "q")
    addRule { name := s!"{adj.obj}-fuse", ruleset := "eq",
              premises := [.eq (v "e") (.c "Comp" [v "g", .c "Comp" [med ts (v "p"), v "r"]]), .rel "Ty" [v "g", v "q", v "p"]],
              actions := [.union (v "e") (.c "Comp" [fused, v "r"])] }
  -- identity: the mediator of the cells is the identity
  addRule (rewrite s!"{adj.obj}-identity" "eq" (med (idx.map fun i => cell i os) obj) (idT obj))
  -- extensionality, by demand: an arrow out of (into) the former is the mediator of its parts
  let hparts := idx.map fun i => seqL (cell i os) (legAr i (v "h"))
  addRule { name := s!"{adj.obj}-ext", ruleset := "eq",
            premises := [.rel "Demand" [v "h"], .rel "Ty" (v "h" :: if adj.left then [obj, v "p"] else [v "p", obj])],
            actions := .union (v "h") (med hparts (v "p")) :: hparts.map fun x => .rel "Demand" [x] }
  -- the action on arrows, a definition by the mediator
  let xs := idx.map fun i => v s!"x{i}"
  let typed := idx.map fun i => Fact.rel "Ty" [v s!"t{i}", v s!"o{i}", v s!"x{i}"]
  let body := if adj.left then med (idx.map fun i => mkComp (ts.getD i default) (cell i xs)) (.c adj.obj xs)
    else med (idx.map fun i => mkComp (cell i os) (ts.getD i default)) obj
  addRule { name := s!"{adj.obj}-map", ruleset := "eq", premises := .eq (v "e") (.c adj.map ts) :: typed,
            actions := [.union (v "e") body] }

def Shape.adjunction (s : Shape) : Adjunction :=
  let n := s.2.length
  { left := s.1 == .variant, obj := s.obName, legs := List.replicate n none,
    cells := (List.range n).map fun i => some (s.cellName i), mediator := s.medName, map := s.mapName,
    objCat := .base, argCat := .base }

def freeAdjunction (sk p : Name) : Adjunction :=
  { left := true, obj := freeObName sk p, legs := [some (legName sk p)], cells := [none],
    mediator := liftName sk p, map := fmapName sk p, objCat := .models sk, argCat := .base }

/-! ## Objects and arrows at an object -/

/-- What emission reads: the checked file, and how words are composed in the theory at hand (the
images of the models, the stated equations proved before the statement). -/
structure EEnv where
  fc : FChecked
  ne : NormEnv

abbrev EmM := ReaderT EEnv EM

def liftE {α : Type} (x : Except String α) : EmM α := fun _ => liftM x

def compW (w1 w2 : Word) : EmM Word := do pure ((← read).ne.comp w1 w2).1

def atomOb (a : Atom) (o : Term) : EmM Term :=
  match a with
  | .sort sk s => pure (apO (fun0 (legName sk s)) o)
  | .model m .. => pure (apO (fun0 (modelC m)) o)
  | .free sk p => do useFree sk p; pure (.c (freeObName sk p) [o])

def atomAr (a : Atom) (h : Term) : EmM Term :=
  match a with
  | .sort sk s => pure (apA (fun0 (legName sk s)) h)
  | .model m .. => pure (apA (fun0 (modelC m)) h)
  | .free sk p => do useFree sk p; pure (.c (fmapName sk p) [h])

def rowShape (k : Former) (r : List (Name × α)) : Shape := (k, r.map (·.1))

/-- The object a word gives at `root`, an object of the word's domain. -/
partial def objAt (root : Term) (w : Word) : EmM Term := do
  let start ← match w.head with
    | none => pure root
    | some (k, r) => do
      let shape := rowShape k r
      useShape shape
      pure (.c shape.obName (← r.mapM fun (_, c) => objAt root c))
  w.atoms.foldlM (fun o a => atomOb a o) start

/-- A checked arrow at `root`, read through the word `pre` from the statement's context to its own. -/
partial def emitArr (pre : Word) (root : Term) : FTm → EmM Term
  | .id x => do pure (idT (← objAt root (← compW pre x)))
  | .seq f g => do pure (mkComp (← emitArr pre root f) (← emitArr pre root g))
  | .sym sk s => do pure (.c (symC sk s) [← objAt root pre])
  | .defn h d => do
    let some df := (← read).fc.def? h d
      | liftE (throw s!"no definition {declName h d}")
    emitArr pre root df.body
  | .proj r l => do
    let shape := rowShape .record r
    useShape shape
    let i := (r.map (·.1)).idxOf l
    pure (.c (shape.cellName i) (← r.mapM fun (_, c) => do objAt root (← compW pre c)))
  | .inj r l => do
    let shape := rowShape .variant r
    useShape shape
    let i := (r.map (·.1)).idxOf l
    pure (.c (shape.cellName i) (← r.mapM fun (_, c) => do objAt root (← compW pre c)))
  | .cone src legs => do
    let shape := rowShape .record legs
    useShape shape
    pure (.c shape.medName ((← legs.mapM fun (_, t) => emitArr pre root t) ++ [← objAt root (← compW pre src)]))
  | .case tgt legs => do
    let shape := rowShape .variant legs
    useShape shape
    pure (.c shape.medName ((← legs.mapM fun (_, t) => emitArr pre root t) ++ [← objAt root (← compW pre tgt)]))
  | .at f t => do emitArr (← compW pre f) root t
  | .map g t => do g.atoms.foldlM (fun h a => atomAr a h) (← emitArr pre root t)
  | .lift sk p t k => do
    useFree sk p
    pure (.c (liftName sk p) [← emitArr pre root t, ← objAt root (← compW pre k)])

/-- How the terms of a sketch are read: each sort's object and each arrow symbol's arrow. -/
structure SkInterp where
  ob : Name → EmM Term
  sym : Name → EmM Term

/-- At the model `k` of the sketch `sk`: its own sorts and symbols there. -/
def SkInterp.at_ (sk : Name) (k : Term) : SkInterp :=
  { ob := fun o => pure (apO (fun0 (legName sk o)) k), sym := fun s => pure (.c (symC sk s) [k]) }

partial def tyAt (I : SkInterp) : Ty → EmM Term
  | .sym o => I.ob o
  | .row k r => do
    let shape := rowShape k r
    useShape shape
    pure (.c shape.obName (← r.mapM fun (_, a) => tyAt I a))
  | a => liftE (throw s!"{a.show} is not an object of the formal kernel")

def rowOfTy (k : Former) : Ty → EmM (List (Name × Ty))
  | .row k' r => if k == k' then pure r else liftE (throw "not a row of that kind")
  | a => liftE (throw s!"{a.show} is not a row")

/-- A term of a sketch (a law's side, a model's image), read by `I`. -/
partial def emitSk (I : SkInterp) : Tm Ty → EmM Term
  | .id a => do pure (idT (← tyAt I a))
  | .seq f g => do pure (mkComp (← emitSk I f) (← emitSk I g))
  | .sym s _ _ => I.sym s
  | .wk _ f => emitSk I f
  | .proj l a _ => do
    let r ← rowOfTy .record a
    let shape := rowShape .record r
    useShape shape
    pure (.c (shape.cellName ((r.map (·.1)).idxOf l)) (← r.mapM fun (_, x) => tyAt I x))
  | .inj l _ b => do
    let r ← rowOfTy .variant b
    let shape := rowShape .variant r
    useShape shape
    pure (.c (shape.cellName ((r.map (·.1)).idxOf l)) (← r.mapM fun (_, x) => tyAt I x))
  | .cone a b legs => do
    let r ← rowOfTy .record b
    let shape := rowShape .record r
    useShape shape
    pure (.c shape.medName ((← legs.mapM fun (_, t) => emitSk I t) ++ [← tyAt I a]))
  | .case a b legs => do
    let r ← rowOfTy .variant a
    let shape := rowShape .variant r
    useShape shape
    pure (.c shape.medName ((← legs.mapM fun (_, t) => emitSk I t) ++ [← tyAt I b]))
  | t => liftE (throw s!"{t.show} is not a term of the formal kernel")

/-! ## From a sketch -/

/-- The generic arrow from `p` into the object `a`: a variable into a sort, a tupling into a record;
and each variable with the object it goes into. -/
partial def genIn (I : SkInterp) (p : Term) (name : String) : Ty → EmM (Term × List (String × Term))
  | .row .record r => do
    let shape := rowShape .record r
    useShape shape
    let parts ← r.zipIdx.mapM fun ((_, a), i) => genIn I p s!"{name}{i}" a
    pure (.c shape.medName (parts.map (·.1) ++ [p]), parts.flatMap (·.2))
  | a => do pure (.v name, [(name, ← tyAt I a)])

/-- `u` from `p`, then the term `t`: projections of a tupling computed, a tupling taken inside. -/
partial def after (I : SkInterp) (p : Term) (u : Term) : Tm Ty → EmM Term
  | .id _ => pure u
  | .seq f g => do after I p (← after I p u f) g
  | .wk _ f => after I p u f
  | t@(.proj l a _) => do
    let r ← rowOfTy .record a
    let shape := rowShape .record r
    let viaCell : EmM Term := do pure (mkComp u (← emitSk I t))
    match u with
    | .c n args =>
      if n == shape.medName && args.length == r.length + 1 then pure (args.getD ((r.map (·.1)).idxOf l) default)
      else viaCell
    | _ => viaCell
  | .cone _ b legs => do
    let r ← rowOfTy .record b
    let shape := rowShape .record r
    useShape shape
    pure (.c shape.medName ((← legs.mapM fun (_, t) => after I p u t) ++ [p]))
  | t => do pure (mkComp u (← emitSk I t))

/-- Whether a side may be the left of a rule: more than a variable, with every variable of the other
side among its own. -/
def ruleOk (l r : Term) : Bool :=
  let trivial : Term → Bool
    | .v _ => true
    | .c "Comp" [.v _, .v _] => true
    | _ => false
  !trivial l && r.vars.all l.vars.contains

/-- The action of the object expression `a` on the homomorphism `h`, `none` when it is closed. -/
partial def actOn (sk : Name) (k1 : Term) (h : Term) : Ty → EmM (Option Term)
  | .sym o => pure (some (apA (fun0 (legName sk o)) h))
  | .row k r => do
    let parts ← r.mapM fun (_, a) => do pure (a, ← actOn sk k1 h a)
    if parts.all (·.2.isNone) then return none
    let shape := rowShape k r
    useShape shape
    pure (some (.c shape.mapName (← parts.mapM fun (a, x) => match x with
      | some x => pure x
      | none => do pure (idT (← tyAt (SkInterp.at_ sk k1) a)))))
  | a => liftE (throw s!"{a.show} is not an object of the formal kernel")

def sketchRules (sk : Sketch) : EmM Unit := do
  let c := Cat.models sk.name
  declareCat c
  let k := v "k"
  let I := SkInterp.at_ sk.name k
  for o in sk.obs do
    declare (legName sk.name o) ⟨[], .fn (.k c) baseC⟩
    addRule { name := s!"{legName sk.name o}-in", ruleset := "typing",
              premises := [.eq (v "x") (apO (fun0 (legName sk.name o)) k), .rel "In" [k, catT c]], actions := [.rel "In" [v "x", catT .base]] }
  for (s, a, b) in sk.ars do
    declare (symC sk.name s) ⟨[.ob (.k c)], arrB⟩
    addRule { name := s!"{symC sk.name s}-ty", ruleset := "typing", premises := [.eq (v "e") (.c (symC sk.name s) [k])],
              actions := [.rel "Ty" [v "e", ← tyAt I a, ← tyAt I b]] }
    -- its square along a homomorphism h : k1 → k2, the homomorphism moved from after the symbol to before it
    let (k1, k2, h) := (v "k1", v "k2", v "h")
    let σ1 := Term.c (symC sk.name s) [k1]
    let σ2 := Term.c (symC sk.name s) [k2]
    let guard := [Fact.rel "Ty" [h, k1, k2], .rel "In" [k1, catT c]]
    match ← actOn sk.name k1 h a, ← actOn sk.name k1 h b with
    | ah, some bh =>
      let after_ := match ah with | some ah => .c "Comp" [ah, .c "Comp" [σ2, v "r"]] | none => .c "Comp" [σ2, v "r"]
      addRule { name := s!"{symC sk.name s}-square", ruleset := "eq", premises := .eq (v "e") (.c "Comp" [σ1, withRest bh]) :: guard,
                actions := [.union (v "e") after_] }
    | some ah, none =>
      addRule { name := s!"{symC sk.name s}-square", ruleset := "eq", premises := .eq (v "e") (.c "Comp" [ah, .c "Comp" [σ2, v "r"]]) :: guard,
                actions := [.union (v "e") (.c "Comp" [σ1, v "r"])] }
    | none, none =>
      addRule { name := s!"{symC sk.name s}-square", ruleset := "eq", premises := [.eq (v "e") σ1, .eq (v "f") σ2] ++ guard,
                actions := [.union (v "e") (v "f")] }
  -- each law at any arrows into its source, with their types: a law is a rule only at a model of
  -- the sketch, and at arrows into its sorts there
  for l in sk.laws do
    let p := v "p"
    let (gen, vars) ← genIn I p "x" l.src
    let src ← tyAt I l.src
    -- at typed arrows into its source, and at its source itself (the law as stated)
    for (inst, u, p, typed) in [("", gen, p, vars.map fun (x, o) => Fact.rel "Ty" [v x, p, o]), (".id", idT src, src, [])] do
      let lhs ← after I p u l.lhs
      let rhs ← after I p u l.rhs
      for (dir, a, b) in [("l", lhs, rhs), ("r", rhs, lhs)] do
        if ruleOk (withRest a) (withRest b) then
          addRule { name := s!"law.{tag [sk.name, l.name]}{inst}.{dir}", ruleset := "eq",
                    premises := .eq (v "e") (withRest a) :: .rel "In" [k, catT c] :: typed, actions := [.union (v "e") (withRest b)] }

/-! ## From an admitted model, and a proved equation between functors -/

def atomFun (a : Atom) : Term :=
  match a with
  | .sort sk s => fun0 (legName sk s)
  | .model m .. => fun0 (modelC m)
  | .free sk p => fun0 (freeObName sk p)

/-- A word of given functors as a functor term, from the category `dom`. -/
def wordFun (dom : Cat) : List Atom → Term
  | [] => fun0 (idFName dom)
  | [a] => atomFun a
  | a :: rest => .c "FComp" [atomFun a, wordFun dom rest]

def declareModel (m : Morphism) : EmM Unit :=
  declare (modelC m.name) ⟨[], .fn (.k (.models m.tgt)) (.k (.models m.src))⟩

/-- An admitted model `M` from `S` to `T`: at every model of T, the reduct is a model of S, its sorts are
the images (a union of functor terms for a sort sent to a sort), its symbols the images. -/
def modelRules (m : Morphism) : EmM Unit := do
  declareModel m
  let (s, t) := (Cat.models m.src, Cat.models m.tgt)
  let k := v "k"
  let mk := apO (fun0 (modelC m.name)) k
  let I := SkInterp.at_ m.tgt k
  addRule { name := s!"{modelC m.name}-in", ruleset := "typing", premises := [.eq (v "x") mk, .rel "In" [k, catT t]], actions := [.rel "In" [v "x", catT s]] }
  for (o, img) in m.obs do
    match img with
    | .sym o' =>
      add [.fact (.union (.c "FComp" [fun0 (modelC m.name), fun0 (legName m.src o)]) (fun0 (legName m.tgt o')))]
    | img =>
      addRule { name := s!"{modelC m.name}-{mangle o}-image", ruleset := "typing",
                premises := [.eq (v "x") (apO (fun0 (legName m.src o)) mk), .rel "In" [k, catT t]], actions := [.union (v "x") (← tyAt I img)] }
  for (σ, img) in m.ars do
    addRule { name := s!"{modelC m.name}-{mangle σ}-image", ruleset := "eq",
              premises := [.eq (v "e") (.c (symC m.src σ) [mk]), .rel "In" [k, catT t]], actions := [.union (v "e") (← emitSk I img)] }

/-- The arrows a model owes, each law of its source at its images, at the generic model of its
target: the law substituted by the images as written, with the model itself not in the theory. -/
def modelDebts (fc : FChecked) (m : Morphism) : List Law :=
  ((fc.c.sketch? m.src).map (·.laws)).getD []

def debtSides (m : Morphism) (l : Law) : EmM (Term × Term) := do
  let g := genericT (.models m.tgt)
  let It := SkInterp.at_ m.tgt g
  let I : SkInterp := { ob := fun o => match m.obs.lookup o with
                          | some a => tyAt It a
                          | none => liftE (throw s!"no image of {o}"),
                        sym := fun s => match m.ars.lookup s with
                          | some f => emitSk It f
                          | none => liftE (throw s!"no image of {s}") }
  pure (← emitSk I l.lhs, ← emitSk I l.rhs)

/-- The leg `L` at an arrow, taken inside a chain, in normal form: a model's image of a sort that is a
sort read through, `L.S.s (M h)` as `L.T.s' h`. -/
partial def legAt (models : List Morphism) (sk o : Name) (t : Term) : Term :=
  match t with
  | .c "Comp" [a, b] => mkComp (legAt models sk o a) (legAt models sk o b)
  | .c "Id" [x] => idT (apO (fun0 (legName sk o)) x)
  | .c "Ap" [.c m [], h] =>
    match models.find? (fun mor => modelC mor.name == m && mor.src == sk) with
    | some mor => match mor.obs.lookup o with
      | some (.sym o') => legAt models mor.tgt o' h
      | _ => apA (fun0 (legName sk o)) t
    | none => apA (fun0 (legName sk o)) t
  | t => apA (fun0 (legName sk o)) t

/-- A proved theorem between arrows, a rule at every object of its context; one between homomorphisms
also at each sort of its target's sketch, its legs read in normal form: equal homomorphisms have equal
components, and a model's strict equations of sorts hold of them. -/
def theoremRules (models : List Morphism) (t : FThm) (lhs rhs : FTm) : EmM Unit := do
  let k := v "k"
  let l ← emitArr Word.idW k lhs
  let r ← emitArr Word.idW k rhs
  let legs : List (String × Term × Term) ← match t.stmt with
    | .arrows _ _ (.models tsk) _ _ => do
      let some sk := (← read).fc.c.sketch? tsk | pure []
      pure (sk.obs.map fun o => (s!".{mangle o}", legAt models tsk o l, legAt models tsk o r))
    | _ => pure []
  for (leg, l, r) in ("", l, r) :: legs do
    let modes : List (String × Term × Term) := match t.mode with
      | .forward => [("l", l, r)]
      | .both => [("l", l, r), ("r", r, l)]
      | .norule => []
    for (dir, a, b) in modes do
      if ruleOk (withRest a) (withRest b) then
        addRule { name := s!"thm.{tag [t.home, t.name]}{leg}.{dir}", ruleset := "eq",
                  premises := [.eq (v "e") (withRest a), .rel "In" [k, catT t.ctx]], actions := [.union (v "e") (withRest b)] }

/-! ## A theory and a statement -/

/-- What a theory has: the sketches declared before the statement, the models admitted, the stated
equations between functors proved, the theorems between arrows proved (with their sides). -/
structure TheoryOf where
  sketches : List Sketch
  models : List Morphism
  allModels : List Morphism
  eqns : List Eqn
  theorems : List (FThm × FTm × FTm)

/-- The theory and the statement `lhs = rhs` posed at the generic object of `ctx`, as commands, typed. -/
def program (fc : FChecked) (th : TheoryOf) (ctx : Cat) (sides : EmM (Term × Term)) (rounds : Nat) : Except String String := do
  let ne : NormEnv := { images := fc.c.morphisms.map fun m => (m.name, m.obs), eqns := th.eqns }
  let env : EEnv := { fc, ne }
  let build : EmM (Term × Term) := do
    declareCat .base
    declareCat ctx
    -- the one generic object of the theory is the statement's: a sketch's rules apply only where a
    -- model of it is reached from there (another sketch may have no model at all)
    add [.fact (.rel "In" [genericT ctx, catT ctx])]
    for sk in th.sketches do sketchRules sk
    for m in th.allModels do declareModel m
    for m in th.models do modelRules m
    for e in th.eqns do
      let dom := match e.long.head? with | some a => a.dom | none => .base
      add [.fact (.union (wordFun dom e.long) (wordFun dom e.short))]
    for (t, l, r) in th.theorems do theoremRules th.models t l r
    let (l, r) ← sides
    pure (l, r)
  let ((l, r), st) ← (build.run env).run {}
  -- the schema, once for each adjunction the terms use
  let schema : EM Unit := do
    for s in st.shapes do s.adjunction.rules
    for (sk, p) in st.frees do (freeAdjunction sk p).rules
  let ((), st) ← schema.run st
  let goal : List Cmd :=
    [.letT "$lhs" l, .letT "$rhs" r, .fact (.rel "Demand" [v "$lhs"]), .fact (.rel "Demand" [v "$rhs"]),
     .fact (.rel "Stmt" [v "$lhs", v "$rhs"]), .fact (.rel "Tick" [.c "Z" []])]
  let round := "(seq (saturate typing) (run eq :until (= $lhs $rhs)) (saturate verdict) (run tick :until (= $lhs $rhs)))"
  let cmds := coreDecls ++ st.decls ++ (coreRules.map Cmd.rule) ++ st.rules ++ goal
    ++ (List.replicate rounds [Cmd.schedule round, .printSize (some "Tick")]).flatten
    ++ [.printSize (some "Proved"), .schedule "(run marker)", .schedule "(seq (saturate typing) (run eq) (saturate verdict))"]
  typeCmds (coreSigs ++ st.sigs) cmds
  pure ("\n".intercalate (cmds.map Cmd.show) ++ "\n")

end Lawvere.Lang.Formal
