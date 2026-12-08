import LawvereNext.Lang.Check

/-!
# The formal kernel: functor expressions and the checker of its forms

A file of the formal kernel has sketches, extensions and models as any other file, checked by
the checker of Check.lean, and besides them functors and arrows between functors. A
context is a category: `Base`, or the models of a sketch. A functor expression is checked from a
category and compared with another by its normal form, a word of given functors (sorts, models as
reducts, free functors) after an optional row: composition goes inside a row first, then each word is
rewritten by the equations that hold by form and by the stated equations between functors, each from
its longer side to its shorter, the leftmost place first. An arrow is checked against two functors
with one context and one target; its formers are those of Check.lean and `lift`, `map`, `at` at a functor.
Nothing here grants an equation between arrows: every square is the prover's.

What an item's typing used (stated equations between functors, models, definitions) is recorded with
it: the prover poses it only when each of those is proved or admitted.
-/

namespace Lawvere.Lang.Formal

open Lawvere.Lang

/-- A category: `Base`, whose objects are the objects, or the models of a sketch. -/
inductive Cat where
  | base
  | models (sk : Name)
deriving BEq, Inhabited

def Cat.show : Cat → String
  | .base => "Base"
  | .models s => s

def Cat.describe : Cat → String
  | .base => "Base"
  | .models s => s!"the models of {s}"

/-- A given functor: the sort `s` of the sketch `sk`, from its models to `Base`; the model `m` from
`src` to `tgt`, as the reduct from the models of `tgt` to those of `src`; the free functor of `sk` along
its parameter sort `p`, from `Base` to the models of `sk`. A sort of an extension is the extension's:
`sort CSeq x`, not `sort Seq x`. -/
inductive Atom where
  | sort (sk s : Name)
  | model (m src tgt : Name)
  | free (sk p : Name)
deriving BEq, Inhabited

def Atom.dom : Atom → Cat
  | .sort sk _ => .models sk
  | .model _ _ tgt => .models tgt
  | .free .. => .base

def Atom.cod : Atom → Cat
  | .sort .. => .base
  | .model _ src _ => .models src
  | .free sk _ => .models sk

def Atom.show : Atom → String
  | .sort _ s => s
  | .model m .. => m
  | .free sk p => form "free" [sk, p]

/-- A functor in normal form, from the category of its context: an optional row of functors into
`Base` (a record or a variant of them), then given functors in order. The empty word is the identity. -/
inductive Word where
  | mk (head : Option (Former × List (Name × Word))) (atoms : List Atom)
deriving Inhabited

def Word.head : Word → Option (Former × List (Name × Word))
  | .mk h _ => h

def Word.atoms : Word → List Atom
  | .mk _ as => as

def Word.idW : Word := .mk none []

def Word.ofAtoms (as : List Atom) : Word := .mk none as

def Word.row (k : Former) (r : List (Name × Word)) : Word := .mk (some (k, r)) []

partial def Word.beq : Word → Word → Bool
  | .mk h as, .mk h' bs =>
    as == bs && match h, h' with
      | none, none => true
      | some (k, r), some (k', r') =>
        k == k' && r.length == r'.length && (r.zip r').all fun ((l, a), (m, b)) => l == m && a.beq b
      | _, _ => false

instance : BEq Word := ⟨Word.beq⟩

partial def Word.show : Word → String
  | .mk none [] => "id"
  | .mk none [a] => a.show
  | .mk h as =>
    let row := match h with
      | none => []
      | some (k, r) =>
        [match k, asTuple r with
          | .record, some parts => form "tuple" (parts.map Word.show)
          | _, _ => form k.show (r.map fun (l, w) => form l [w.show])]
    match row ++ as.map Atom.show with
    | [x] => x
    | xs => form "seq" xs

/-- The category a word goes into, from the category `dom`. -/
def Word.cod (dom : Cat) (w : Word) : Cat :=
  match w.atoms.getLast? with
  | some a => a.cod
  | none => if w.head.isSome then .base else dom

/-- An equation between functors, stated by a theorem: used from its longer side to its shorter. -/
structure Eqn where
  /-- The theorem that states it, by its home sketch and its name. -/
  home : Name
  name : Name
  long : List Atom
  short : List Atom

/-- What a word is rewritten by: the images of each model's object symbols, and the stated equations
in the order of the file. -/
structure NormEnv where
  images : List (Name × List (Name × Ty)) := []
  eqns : List Eqn := []

/-- One rewriting step at the front of the list of atoms, the equations by form first: the free
functor along `p` then the sort `p` is the identity; a model then a sort it sends to a sort is that
sort; then each stated equation. -/
def NormEnv.stepAt (ne : NormEnv) : List Atom → Option (List Atom × Option (Name × Name))
  | .free sk p :: .sort sk' p' :: rest => if sk == sk' && p == p' then some (rest, none) else eqn (.free sk p :: .sort sk' p' :: rest)
  | as@(.model m src tgt :: .sort sk s :: rest) =>
    match (ne.images.lookup m).bind (·.lookup s) with
    | some (.sym s') => if sk == src then some (.sort tgt s' :: rest, none) else eqn as
    | _ => eqn as
  | as => eqn as
where
  eqn (as : List Atom) : Option (List Atom × Option (Name × Name)) :=
    ne.eqns.findSome? fun e =>
      if e.long.isPrefixOf as then some (e.short ++ as.drop e.long.length, some (e.home, e.name)) else none

/-- The atoms rewritten to a normal form, the leftmost place first, and the stated equations used.
Every step shortens the list, so this ends. -/
partial def NormEnv.normAtoms (ne : NormEnv) (as : List Atom) : List Atom × List (Name × Name) :=
  let step (as : List Atom) : Option (List Atom × Option (Name × Name)) :=
    (List.range as.length).findSome? fun i => (ne.stepAt (as.drop i)).map fun (r, e) => (as.take i ++ r, e)
  let rec loop (as : List Atom) (used : List (Name × Name)) : List Atom × List (Name × Name) :=
    match step as with
    | some (as', e) => loop as' (used ++ e.toList)
    | none => (as, used)
  loop as []

/-- `w1` then `w2`, in normal form: composition goes inside a row of `w2`; and the equations used. -/
partial def NormEnv.comp (ne : NormEnv) (w1 w2 : Word) : Word × List (Name × Name) :=
  match w2.head with
  | some (k, r) =>
    let parts := r.map fun (l, c) => (l, ne.comp w1 c)
    let (atoms, used) := ne.normAtoms w2.atoms
    (.mk (some (k, parts.map fun (l, (c, _)) => (l, c))) atoms, (parts.flatMap fun (_, (_, u)) => u) ++ used)
  | none =>
    let (atoms, used) := ne.normAtoms (w1.atoms ++ w2.atoms)
    (.mk w1.head atoms, used)

/-- A word without its last atoms `g`, when it ends with them. -/
def Word.stripSuffix (x : Word) (g : List Atom) : Option Word :=
  if g.isEmpty then some x
  else if g.isSuffixOf x.atoms then some (.mk x.head (x.atoms.take (x.atoms.length - g.length))) else none

/-- A word without its first atoms `f`, when it has no row and starts with them. -/
def Word.stripPrefix (x : Word) (f : List Atom) : Option Word :=
  if x.head.isNone && f.isPrefixOf x.atoms then some (.ofAtoms (x.atoms.drop f.length)) else none

/-- An arrow between functors, checked: the formers of Check.lean, an arrow symbol of the context's sketch
at its generic model, a definition by reference, and `at`, `map`, `lift` at functors in normal form. A
projection and an injection carry the row they are at, a tupling its source and a case its target. -/
inductive FTm where
  | id (x : Word)
  | seq (f g : FTm)
  | sym (sk s : Name)
  | defn (home d : Name)
  | proj (row : List (Name × Word)) (l : Name)
  | cone (src : Word) (legs : List (Name × FTm))
  | inj (row : List (Name × Word)) (l : Name)
  | case (tgt : Word) (legs : List (Name × FTm))
  /-- `t`, an arrow of the category `f` goes into, at `f`. -/
  | at (f : Word) (t : FTm)
  /-- The functor `g`, given functors only, at the arrow `t`. -/
  | map (g : Word) (t : FTm)
  /-- The mediator of the free functor of `sk` along `p`: from `(seq A Free)` to `k`, for `t` from A to
  `(seq k p)`. -/
  | lift (sk p : Name) (t : FTm) (k : Word)
deriving Inhabited

/-- What the typing of an item used: stated equations between functors, models, definitions. -/
structure Deps where
  /-- Stated equations between functors, by their theorems' home and name. -/
  eqns : List (Name × Name) := []
  models : List Name := []
  defs : List (Name × Name) := []

def Deps.union (a b : Deps) : Deps :=
  ⟨(a.eqns ++ b.eqns).eraseDups, (a.models ++ b.models).eraseDups, (a.defs ++ b.defs).eraseDups⟩

/-- A functor, named. -/
structure FunctorD where
  name : Name
  dom : Cat
  cod : Cat
  word : Word
  written : Ob
  deps : Deps

/-- A definition of the formal kernel: its home sketch (the empty name at the top level), its
context, its ends and their target, and its body. -/
structure FDef where
  home : Name
  name : Name
  ctx : Cat
  src : Word
  tgt : Word
  cod : Cat
  body : FTm
  written : Ar
  deps : Deps
  admitted : Bool := false

/-- One equation a theorem between functors owes: for the arrow symbol `s` of the target's sketch,
its image under the two functors, from `src` to `tgt`. -/
structure Owes where
  sym : Name
  lhs : FTm
  rhs : FTm
  src : Word
  tgt : Word

/-- A theorem: between arrows (its chain of sides, of one type), or between functors (what it owes). -/
inductive FStmt where
  | arrows (src tgt : Word) (cod : Cat) (steps : List FTm) (written : List Ar)
  | functors (lhs rhs : Word) (target : Name) (owes : List Owes) (written : List Ar)

structure FThm where
  home : Name
  name : Name
  ctx : Cat
  mode : RuleMode
  stmt : FStmt
  deps : Deps
  admitted : Bool := false

/-- A declaration of the file, in order. -/
inductive FItem where
  | decl (d : Decl)
  | functor (f : FunctorD)
  | defn (home name : Name)
  | thm (home name : Name)

/-- A checked file of the formal kernel: the checked sketches and models, then functors and what is over them. -/
structure FChecked where
  c : Checked := {}
  functors : List FunctorD := []
  eqns : List Eqn := []
  defs : List FDef := []
  thms : List FThm := []
  items : List FItem := []

def FChecked.normEnv (e : FChecked) : NormEnv :=
  { images := e.c.morphisms.map fun m => (m.name, m.obs), eqns := e.eqns }

def FChecked.def? (e : FChecked) (home n : Name) : Option FDef := e.defs.find? fun d => d.home == home && d.name == n

def FChecked.thm? (e : FChecked) (home n : Name) : Option FThm := e.thms.find? fun t => t.home == home && t.name == n

/-- The context of the items over the sketch `home`: `Base` at the top level. -/
def homeCat (home : Name) : Cat := if home.isEmpty then .base else .models home

/-! ## The checking monad -/

structure FCtx where
  env : FChecked
  decl : String
  pos : Pos
  /-- The category the arrow being checked is in: its ends are functors from it. -/
  cx : Cat := .base

abbrev FM := ReaderT FCtx (StateT Deps (Except Error))

def ffail {α : Type} (p : Pos) (sub : Option String) (lines : List String) : FM α := do
  throw (.check ⟨p, (← read).decl, sub, .formal lines⟩)

def undetermined {α : Type} (p : Pos) (sub : String) (e : End) : FM α := do
  throw (.check ⟨p, (← read).decl, some sub, .undetermined e⟩)

def isUndetermined : Error → Bool
  | .check ⟨_, _, _, .undetermined _⟩ => true
  | _ => false

/-- `x`, or `none` when it needs an end it cannot find; nothing it recorded is kept then. -/
def attempt {α : Type} (x : FM α) : FM (Option α) := do
  let saved ← get
  try some <$> x
  catch e => if isUndetermined e then do set saved; pure none else throw e

def runFM {α : Type} (env : FChecked) (decl : String) (p : Pos) (x : FM α) (cx : Cat := .base) : Except Error (α × Deps) :=
  (x.run { env, decl, pos := p, cx }).run {}

def inCat {α : Type} (c : Cat) (x : FM α) : FM α := withReader (fun ctx => { ctx with cx := c }) x

def useEqns (used : List (Name × Name)) : FM Unit := modify fun d => { d with eqns := (d.eqns ++ used).eraseDups }

def comp (w1 w2 : Word) : FM Word := do
  let (w, used) := (← read).env.normEnv.comp w1 w2
  useEqns used
  pure w

def compAll (ws : List Word) : FM Word := ws.foldlM comp Word.idW

/-- The atoms of a word that has no row, for `map`: the action of a record or a variant on arrows is
written out, not a form. -/
def givenOnly (p : Pos) (sub : String) (w : Word) : FM (List Atom) := do
  if w.head.isSome then ffail p (some sub) ["map is at a functor made of sorts, models and free functors: the action of a record or a variant on arrows is written out with projections and a tupling, or injections and cases"]
  pure w.atoms

/-! ## Names and functor expressions -/

/-- What else a name is, among the names a functor's may not be: a sort or an arrow symbol of a
sketch, a model, or a functor. -/
def FChecked.nameUse (e : FChecked) (n : Name) : Option String :=
  (e.c.sketches.findSome? fun sk =>
    if sk.obs.contains n then some s!"a sort of {sk.name}"
    else if (sk.ars.lookup n).isSome then some s!"an arrow symbol of {sk.name}" else none)
  |>.orElse fun _ =>
    if (e.c.sketch? n).isSome then some "a sketch"
    else if e.c.morphisms.any (·.name == n) then some "a model"
    else if e.functors.any (·.name == n) then some "a functor" else none

def checkCatName (p : Pos) (n : Name) : FM Cat := do
  if n == "Base" then return .base
  unless ((← read).env.c.sketch? n).isSome do ffail p none [s!"unknown category {n}: Base, or a sketch declared before"]
  pure (.models n)

/-- The free functor of the sketch `sk` along `p`: the conditions of `data … free`, and a sketch
with exactly one parameter sort, `p`. -/
def checkFree (p : Pos) (sk q : Name) : FM Unit := do
  let env := (← read).env
  let some fr := env.c.sketch? sk
    | ffail p none [s!"unknown sketch {sk}"]
  let into (o : Name) := fr.ars.any fun (_, _, b) => b.beq (.sym o)
  let params := fr.obs.filter (!into ·)
  unless params.length == 1 do
    ffail p none [if params.isEmpty then s!"(free {sk} {q}): {sk} has no parameter sort, a sort no arrow symbol goes into"
      else s!"(free {sk} {q}): {sk} has the parameter sorts {", ".intercalate params}, the sorts no arrow symbol goes into",
      "a free functor is along the one parameter sort of a sketch"]
  unless params == [q] do
    ffail p none [s!"(free {sk} {q}): {q} is not the parameter sort of {sk}, which is {", ".intercalate params}"]
  -- the rest of the conditions are those of a data type free on the sketch
  match checkDataFree env.c p "Free" ["X"] sk [(q, .name p "X")] with
  | .ok _ => pure ()
  | .error (.check e) => throw (.check { e with decl := (← read).decl })
  | .error e => throw e

/-- A name in a functor expression, at a point whose category is `c`: `id`, a sort of `c`'s sketch, a
functor declared from `c`, or a model into `c`'s sketch. -/
def resolveFunctor (p : Pos) (c : Cat) (n : Name) : FM (Word × Cat × Deps) := do
  let env := (← read).env
  if n == "id" then return (Word.idW, c, {})
  let asSort : List (Word × Cat × Deps × String) := match c with
    | .models sk => match env.c.sketch? sk with
      | some s => if s.obs.contains n then [(.ofAtoms [.sort sk n], .base, {}, s!"the sort {n} of {sk}")] else []
      | none => []
    | .base => []
  let asFunctor := (env.functors.filter (·.name == n)).map fun f => (f.word, f.cod, f.deps, s!"the functor {n}")
  let asModel := (env.c.morphisms.filter (·.name == n)).map fun m =>
    (Word.ofAtoms [.model m.name m.src m.tgt], Cat.models m.src, ({ models := [m.name] } : Deps), s!"the model {n}")
  match asSort ++ asFunctor ++ asModel with
  | [] => ffail p (some n) [s!"unknown functor {n} at {c.describe}: not a sort of its sketch, a functor or a model"]
  | [(w, d, deps, what)] =>
    let from_ := match asFunctor.isEmpty, asModel.isEmpty with
      | false, _ => (env.functors.find? (·.name == n)).map (·.dom)
      | _, false => (env.c.morphisms.find? (·.name == n)).map fun m => Cat.models m.tgt
      | _, _ => some c
    if from_ != some c then
      ffail p (some n) [s!"{what} goes from {(from_.getD c).describe}, and is used at {c.describe}"]
    pure (w, d, deps)
  | many => ffail p (some n) ([s!"{n} has several readings at {c.describe}:"] ++ many.map (·.2.2.2))

def obPos : Ob → Pos
  | .name p _ | .app p _ _ | .row p _ _ | .tuple p _ | .exp p _ _ | .lim p _ _ => p

/-- A functor expression from the category `c`: its normal form and the category it goes into. -/
partial def checkFun (c : Cat) : Ob → FM (Word × Cat)
  | .name p n => do
    let (w, d, deps) ← resolveFunctor p c n
    modify (·.union deps)
    -- a functor's word, read under the equations stated since it was declared
    pure (← comp Word.idW w, d)
  | .app p "seq" parts => do
    let mut w := Word.idW
    let mut here := c
    for part in parts do
      let (w', d) ← checkFun here part
      w ← comp w w'
      here := d
    pure (w, here)
  | .app p "free" [.name _ sk, .name _ q] => do
    unless c == .base do ffail p (some (form "free" [sk, q])) [s!"a free functor goes from Base, and is used at {c.describe}"]
    checkFree p sk q
    pure (.ofAtoms [.free sk q], .models sk)
  | o@(.row p k r) => do
    let r ← match canonical r with
      | .ok r => pure r
      | .error l => ffail p (some o.show) [s!"the label {l} occurs twice"]
    rowOf p o.show k r
  | o@(.tuple p parts) => rowOf p o.show .record (parts.zipIdx.map fun (a, i) => (toString (i + 1), a))
  | o@(.exp p _ _) => ffail p (some o.show) ["a function space is not a functor former in this design: (=> P B) has no action on homomorphisms"]
  | o => ffail (obPos o) (some o.show) ["not a functor expression: a sort, a functor, a model, id, (free T p), (seq F …), or a record, variant or tuple of functors into Base"]
where
  rowOf (p : Pos) (sub : String) (k : Former) (r : List (Name × Ob)) : FM (Word × Cat) := do
    let parts ← r.mapM fun (l, a) => do
      let (w, d) ← checkFun c a
      unless d == .base do ffail p (some sub) [s!"the entry {l} goes into {d.describe}: the entries of a row of functors go into Base"]
      pure (l, w)
    pure (.row k parts, .base)

/-- An object expression over the sketch `sk` (its sorts and rows) as a word from its models. -/
partial def tyWord (sk : Name) : Ty → Except String Word
  | .sym o => pure (.ofAtoms [.sort sk o])
  | .row k r => do pure (.row k (← r.mapM fun (l, a) => do pure (l, ← tyWord sk a)))
  | a => throw s!"{a.show} is not in a file of the formal kernel: its types are sorts and rows"

/-! ## Arrows -/

def expectW (p : Pos) (sub : String) (e : End) (expected found : Word) : FM Unit := do
  unless expected.beq found do
    ffail p (some sub) [s!"expected {e.show}: {expected.show}", s!"found {e.show}:    {found.show}"]

/-- The row of a record or a variant, as asked, that the word is. -/
def rowAt (p : Pos) (sub : String) (e : End) (k : Former) (w : Word) : FM (List (Name × Word)) := do
  match w.head, w.atoms with
  | some (k', r), [] => if k == k' then return r else pure ()
  | _, _ => pure ()
  ffail p (some sub) [s!"the {e.show} must be a {k.show}", s!"{e.show}: {w.show}"]

/-- A name of an arrow in the context: an arrow symbol of its sketch, or a definition made in it. -/
def arrowName (p : Pos) (n : Name) : FM (Word × Word × FTm) := do
  let ctx ← read
  let env := ctx.env
  let home := match ctx.cx with
    | .base => ""
    | .models sk => sk
  let asSym ← match ctx.cx with
    | .models sk => match (env.c.sketch? sk).bind (·.ars.lookup n) with
      | some (a, b) => match tyWord sk a, tyWord sk b with
        | .ok a, .ok b => pure [(a, b, FTm.sym sk n)]
        | .error why, _ | _, .error why => ffail p (some n) [why]
      | none => pure []
    | .base => pure []
  let asDef := (env.def? home n).toList.map fun d => (d.src, d.tgt, FTm.defn home n)
  match asSym ++ asDef with
  | [x] =>
    if !asDef.isEmpty then modify fun d => { d with defs := (d.defs ++ [(home, n)]).eraseDups }
    pure x
  | [] =>
    ffail p (some n) [s!"unknown arrow {n} at {ctx.cx.describe}: neither an arrow symbol of its sketch nor a definition made there before",
      "a definition of another context is used there with (at F d)"]
  | _ => ffail p (some n) [s!"{n} is both an arrow symbol and a definition at {ctx.cx.describe}"]

def mexpOb : MExp → Ob
  | .generic p => .name p "id"
  | .name p n => .name p n
  | .app p n args => .app p n args
  | .seq p parts => .app p "seq" (parts.map mexpOb)

/-- A chain of checked parts from the source `x`. -/
def chain (x : Word) : List FTm → FTm
  | [] => .id x
  | [t] => t
  | t :: ts => .seq t (chain x ts)

def posOf (f : Ar) : Pos :=
  match f with
  | .id p | .seq p _ | .name p _ | .proj p _ | .cone p _ | .inj p _ | .case p _ | .source p _ _ | .target p _ _
  | .lit p _ | .fold p _ _ | .foldAlg p _ _ | .map p _ _ | .along p _ _ | .atIn p _ _ | .ask p | .run p _ | .sub p _ _
  | .curry p _ | .ev p | .leg p _ _ _ | .mediate p _ _ _ | .split p _ | .atM p _ _ | .lift p _ | .mapF p _ _ => p

/-- The legs in canonical order of their labels, or the label written twice. -/
def canonicalLegs {α : Type} (p : Pos) (sub : String) (legs : List (Name × α)) : FM (List (Name × α)) :=
  match canonical legs with
  | .ok r => pure r
  | .error l => ffail p (some sub) [s!"the label {l} occurs twice"]

def canonicalLabels {α : Type} (p : Pos) (sub : String) (legs : List (Name × α)) : FM (List Name) := do
  pure ((← canonicalLegs p sub legs).map (·.1))

def sortLegs {α : Type} [Inhabited α] (legs : List (Name × α)) : List (Name × α) :=
  match canonical legs with
  | .ok r => r
  | .error _ => legs

/-- A record or a variant is of functors into `Base`: the ends of a tupling or a case, and of its legs,
go there. -/
def intoBase (p : Pos) (sub : String) (ws : List Word) : FM Unit := do
  let cx := (← read).cx
  for w in ws do
    unless w.cod cx == .base do
      ffail p (some sub) [s!"{w.show} goes into {(w.cod cx).describe}: a tupling or a case is of arrows between functors into Base"]

/-- A tupling from `a` of legs found with their targets. -/
def tuplingOf (p : Pos) (sub : String) (a : Word) (legs : List (Name × Word × FTm)) : FM (Word × Word × FTm) := do
  let legs ← canonicalLegs p sub legs
  intoBase p sub (a :: legs.map (·.2.1))
  pure (a, .row .record (legs.map fun (l, b, _) => (l, b)), .cone a (legs.map fun (l, _, t) => (l, t)))

/-- A case into `b` of legs found with their sources. -/
def casesOf (p : Pos) (sub : String) (b : Word) (legs : List (Name × Word × FTm)) : FM (Word × Word × FTm) := do
  let legs ← canonicalLegs p sub legs
  intoBase p sub (b :: legs.map (·.2.1))
  pure (.row .variant (legs.map fun (l, a, _) => (l, a)), b, .case b (legs.map fun (l, _, t) => (l, t)))

mutual

/-- Both ends found from the expression alone. -/
partial def synth (f : Ar) : FM (Word × Word × FTm) := do
  match f with
  | .name p n => arrowName p n
  | .seq p parts => do
    let some (first, rest) := parts.head?.map ((·, parts.drop 1))
      | undetermined p f.show .source
    let (a, b, t) ← synth first
    let (b', t') ← rest.foldlM (init := (b, t)) fun (x, acc) g => do
      let (y, u) ← fromSrc g x
      pure (y, FTm.seq acc u)
    pure (a, b', t')
  | .along p m g => atF p f.show (.name p m) g
  | .atM p k g => atF p f.show (mexpOb k) g
  | .map p d [g] => mapF p f.show (.name p d) g
  | .mapF p d g => mapF p f.show d g
  | .source p a g => do
    let (wa, _) ← checkFun (← read).cx a
    let (b, t) ← fromSrc g wa
    pure (wa, b, t)
  | .target p b g => do
    let (wb, _) ← checkFun (← read).cx b
    let (a, t) ← toTgt g wb
    pure (a, wb, t)
  | .cone p legs => do
    let legs ← legs.mapM fun (l, g) => do pure (l, ← synth g)
    let some (_, (a, _, _)) := legs.head?
      | undetermined p f.show .source
    for (_, (a', _, _)) in legs do expectW p f.show .source a a'
    tuplingOf p f.show a (legs.map fun (l, (_, b, t)) => (l, b, t))
  | .case p legs => do
    let legs ← legs.mapM fun (l, g) => do pure (l, ← synth g)
    let some (_, (_, b, _)) := legs.head?
      | undetermined p f.show .target
    for (_, (_, b', _)) in legs do expectW p f.show .target b b'
    casesOf p f.show b (legs.map fun (l, (a, _, t)) => (l, a, t))
  | .id p => undetermined p f.show .source
  | .proj p _ => undetermined p f.show .source
  | .inj p _ => undetermined p f.show .target
  | .lift p _ => undetermined p f.show .source
  | f => ffail default (some f.show) ["not an arrow expression of the formal kernel: data, folds, function spaces, contexts, diagrams and evaluation are not supported"]

/-- The target found from the source `x`. -/
partial def fromSrc (f : Ar) (x : Word) : FM (Word × FTm) := do
  match f with
  | .id _ => pure (x, .id x)
  | .proj p l => do
    let r ← rowAt p f.show .source .record x
    let some b := r.lookup l
      | ffail p (some f.show) [s!"the source has no field {l}", s!"source: {x.show}"]
    pure (b, .proj r l)
  | .seq _ parts => parts.foldlM (init := (x, FTm.id x)) fun (y, acc) g => do
      let (z, u) ← fromSrc g y
      pure (z, match acc with | .id _ => u | acc => .seq acc u)
  | .cone p legs => do
    let legs ← legs.mapM fun (l, g) => do let (b, t) ← fromSrc g x; pure (l, b, t)
    let (_, b, t) ← tuplingOf p f.show x legs
    pure (b, t)
  | .case p legs => do
    let r ← rowAt p f.show .source .variant x
    let legs ← legs.mapM fun (l, g) => do
      let some a := r.lookup l
        | ffail p (some f.show) [s!"the source has no alternative {l}", s!"source: {x.show}"]
      let (b, t) ← fromSrc g a
      pure (l, a, b, t)
    let some (_, _, b, _) := legs.head?
      | undetermined p f.show .target
    for (_, _, b', _) in legs do expectW p f.show .target b b'
    let (_, _, t) ← casesOf p f.show b (legs.map fun (l, a, _, t) => (l, a, t))
    unless (r.map (·.1)) == (legs.map (·.1)) do
      ffail p (some f.show) ["a case has one leg for each alternative of its source", s!"source: {x.show}"]
    pure (b, t)
  | .map p d [g] => mapFrom p f.show (.name p d) g x
  | .mapF p d g => mapFrom p f.show d g x
  | _ => do
    let (a, b, t) ← synth f
    expectW (posOf f) f.show .source x a
    pure (b, t)

/-- The source found from the target `y`. -/
partial def toTgt (f : Ar) (y : Word) : FM (Word × FTm) := do
  match f with
  | .id _ => pure (y, .id y)
  | .inj p l => do
    let r ← rowAt p f.show .target .variant y
    let some a := r.lookup l
      | ffail p (some f.show) [s!"the target has no alternative {l}", s!"target: {y.show}"]
    pure (a, .inj r l)
  | .seq _ parts => parts.reverse.foldlM (init := (y, FTm.id y)) fun (z, acc) g => do
      let (a, u) ← toTgt g z
      pure (a, match acc with | .id _ => u | acc => .seq u acc)
  | .case p legs => do
    let legs ← legs.mapM fun (l, g) => do let (a, t) ← toTgt g y; pure (l, a, t)
    let (a, _, t) ← casesOf p f.show y legs
    pure (a, t)
  | .cone p legs => do
    let r ← rowAt p f.show .target .record y
    let legs ← legs.mapM fun (l, g) => do
      let some b := r.lookup l
        | ffail p (some f.show) [s!"the target has no field {l}", s!"target: {y.show}"]
      let (a, t) ← toTgt g b
      pure (l, a, b, t)
    let some (_, a, _, _) := legs.head?
      | undetermined p f.show .source
    for (_, a', _, _) in legs do expectW p f.show .source a a'
    unless (r.map (·.1)) == (legs.map (·.1)) do
      ffail p (some f.show) ["a cone has one leg for each field of its target", s!"target: {y.show}"]
    let (_, _, t) ← tuplingOf p f.show a (legs.map fun (l, _, b, t) => (l, b, t))
    pure (a, t)
  | .lift p g => do
    -- for lifts into y: g goes from A to y's object at the parameter sort
    let (sk, q) ← liftInto p f.show y
    let (a, t) ← toTgt g (← comp y (.ofAtoms [.sort sk q]))
    pure (← comp a (.ofAtoms [.free sk q]), .lift sk q t y)
  | .map p d [g] => mapTo p f.show (.name p d) g y
  | .mapF p d g => mapTo p f.show d g y
  | _ => do
    let (a, b, t) ← synth f
    expectW (posOf f) f.show .target y b
    pure (a, t)

/-- Checked against both ends. -/
partial def check (f : Ar) (x y : Word) : FM FTm := do
  match f with
  | .id p => do expectW p f.show .target x y; pure (.id x)
  | .seq p parts => do
    -- the known end threaded from the left, then from the right; one part left between them
    let mut cur := x
    let mut left : List FTm := []
    let mut i := 0
    for g in parts do
      match ← attempt (fromSrc g cur) with
      | some (z, t) => cur := z; left := left ++ [t]; i := i + 1
      | none => break
    if i == parts.length then
      expectW p f.show .target y cur
      return chain x left
    let mut cur' := y
    let mut right : List FTm := []
    let mut j := parts.length
    while j > i + 1 do
      match ← attempt (toTgt (parts.getD (j - 1) default) cur') with
      | some (a, t) => cur' := a; right := t :: right; j := j - 1
      | none => break
    if j == i + 1 then
      let mid ← check (parts.getD i default) cur cur'
      return chain x (left ++ [mid] ++ right)
    undetermined p (parts.getD i default).show .target
  | .cone p legs => do
    let r ← rowAt p f.show .target .record y
    unless (r.map (·.1)) == (← canonicalLabels p f.show legs) do
      ffail p (some f.show) ["a cone has one leg for each field of its target", s!"target: {y.show}"]
    intoBase p f.show [x, y]
    let legs ← legs.mapM fun (l, g) => do pure (l, ← check g x ((r.lookup l).getD default))
    pure (.cone x (sortLegs legs))
  | .case p legs => do
    let r ← rowAt p f.show .source .variant x
    unless (r.map (·.1)) == (← canonicalLabels p f.show legs) do
      ffail p (some f.show) ["a case has one leg for each alternative of its source", s!"source: {x.show}"]
    intoBase p f.show [x, y]
    let legs ← legs.mapM fun (l, g) => do pure (l, ← check g ((r.lookup l).getD default) y)
    pure (.case y (sortLegs legs))
  | .proj p l => do
    let (b, t) ← fromSrc f x
    expectW p f.show .target y b
    pure t
  | .inj p l => do
    let (a, t) ← toTgt f y
    expectW p f.show .source x a
    pure t
  | .lift p g => do
    let (sk, q) ← liftInto p f.show y
    let some a := x.stripSuffix [.free sk q]
      | ffail p (some f.show) [s!"a lift into a model of {sk} goes from a functor followed by (free {sk} {q})", s!"source: {x.show}"]
    let t ← check g a (← comp y (.ofAtoms [.sort sk q]))
    pure (.lift sk q t y)
  | .map p d [g] => mapBoth p f.show (.name p d) g x y
  | .mapF p d g => mapBoth p f.show d g x y
  | _ => do
    let (a, b, t) ← synth f
    expectW (posOf f) f.show .source x a
    expectW (posOf f) f.show .target y b
    pure t

/-- `(at F g)`: `g` is checked at the category `F` goes into, and prefixed by `F`. -/
partial def atF (p : Pos) (sub : String) (fo : Ob) (g : Ar) : FM (Word × Word × FTm) := do
  let (wf, d) ← checkFun (← read).cx fo
  let (a, b, t) ← inCat d (synth g)
  pure (← comp wf a, ← comp wf b, .at wf t)

/-- `(map G g)` with `g` found on its own. -/
partial def mapF (p : Pos) (sub : String) (go : Ob) (g : Ar) : FM (Word × Word × FTm) := do
  let (a, b, t) ← synth g
  let wg ← mapFunctor p sub go a
  pure (← comp a wg, ← comp b wg, .map wg t)

/-- The functor of a `map` at arrows whose source is `a`: checked from the category they go into. -/
partial def mapFunctor (p : Pos) (sub : String) (go : Ob) (a : Word) : FM Word := do
  let (wg, _) ← checkFun (a.cod (← read).cx) go
  discard <| givenOnly p sub wg
  pure wg

partial def mapFrom (p : Pos) (sub : String) (go : Ob) (g : Ar) (x : Word) : FM (Word × FTm) := do
  match ← attempt (synth g) with
  | some (a, b, t) =>
    let wg ← mapFunctor p sub go a
    expectW p sub .source x (← comp a wg)
    pure (← comp b wg, .map wg t)
  | none => undetermined p sub .target

partial def mapTo (p : Pos) (sub : String) (go : Ob) (g : Ar) (y : Word) : FM (Word × FTm) := do
  match ← attempt (synth g) with
  | some (a, b, t) =>
    let wg ← mapFunctor p sub go a
    expectW p sub .target y (← comp b wg)
    pure (← comp a wg, .map wg t)
  | none => undetermined p sub .source

/-- `(map G g)` against both ends: `g` found on its own, or `G` taken off the end of both. -/
partial def mapBoth (p : Pos) (sub : String) (go : Ob) (g : Ar) (x y : Word) : FM FTm := do
  match ← attempt (synth g) with
  | some (a, b, t) =>
    let wg ← mapFunctor p sub go a
    expectW p sub .source x (← comp a wg)
    expectW p sub .target y (← comp b wg)
    pure (.map wg t)
  | none =>
    -- the functor is checked from the category its arrow is in, which only its ends tell
    let candidates := (← read).env.c.sketches.map (Cat.models ·.name) ++ [Cat.base]
    let mut found : Option (Word × Word × Word) := none
    for c in candidates do
      if found.isSome then break
      if let some (wg, _) ← attempt (checkFunQuiet c go) then
        if let (some a, some b) := (x.stripSuffix wg.atoms, y.stripSuffix wg.atoms) then
          if wg.head.isNone && !wg.atoms.isEmpty then found := some (wg, a, b)
    let some (wg, a, b) := found
      | ffail p (some sub) ["its ends cannot be found: give them, as (from A f) or (to B f), or write the arrow so that its ends are found"]
    let t ← check g a b
    pure (.map wg t)

/-- A functor expression checked from `c`, an error of it read as an end not found. -/
partial def checkFunQuiet (c : Cat) (o : Ob) : FM (Word × Cat) := do
  let saved ← get
  try checkFun c o
  catch _ => do set saved; undetermined default o.show .source

/-- The free functor a lift into `y` is the mediator of: the one free on the sketch `y` goes into. -/
partial def liftInto (p : Pos) (sub : String) (y : Word) : FM (Name × Name) := do
  let ctx ← read
  match y.cod ctx.cx with
  | .models sk =>
    let frees := ctx.env.functors.filterMap fun f => match f.word.atoms with
      | [.free s q] => if s == sk && f.word.head.isNone then some q else none
      | _ => none
    let fromWords := (frees ++ freeAtoms y).eraseDups
    match fromWords with
    | [q] => pure (sk, q)
    | _ =>
      -- the one parameter sort of the sketch, when it is free on it
      match ctx.env.c.sketch? sk with
      | some s =>
        let into (o : Name) := s.ars.any fun (_, _, b) => b.beq (.sym o)
        match s.obs.filter (!into ·) with
        | [q] => do checkFree p sk q; pure (sk, q)
        | _ => ffail p (some sub) [s!"a lift goes into the models of a sketch with a free functor: {sk} has none"]
      | none => ffail p (some sub) [s!"unknown sketch {sk}"]
  | .base => ffail p (some sub) ["a lift goes into the models of a sketch: its target goes into Base"]
where
  freeAtoms (w : Word) : List Name := w.atoms.filterMap fun | .free s q => if s == (match w.cod .base with | .models x => x | _ => "") then some q else none | _ => none

end

/-! ## Declarations -/

/-- The first category a functor expression names, if any: where it goes from. -/
partial def inferDom (env : FChecked) : Ob → Option Cat
  | .name _ n =>
    match env.functors.find? (·.name == n) with
    | some f => some f.dom
    | none => (env.c.morphisms.find? (·.name == n)).map fun m => Cat.models m.tgt
  | .app _ "seq" parts => parts.findSome? (inferDom env)
  | .app _ "free" _ => some .base
  | .row _ _ r => r.findSome? fun (_, a) => inferDom env a
  | .tuple _ parts => parts.findSome? (inferDom env)
  | _ => none

/-- A side of a theorem between functors, read as an arrow expression, as a functor expression. -/
partial def arToOb : Ar → Option Ob
  | .id p => some (.name p "id")
  | .name p n => some (.name p n)
  | .seq p parts@(_ :: _) => (.app p "seq") <$> parts.mapM arToOb
  | _ => none

/-- Whether a law's or an image's term is one of the forms a file of the formal kernel has: symbols,
identities, composites, projections, tuplings, injections and cases. -/
partial def tmOk : Tm Ty → Bool
  | .id _ | .sym .. | .proj .. | .inj .. => true
  | .seq f g => tmOk f && tmOk g
  | .cone _ _ legs | .case _ _ legs => legs.all (tmOk ·.2)
  | .wk c f => c.isUnit && tmOk f
  | _ => false

partial def tyOk : Ty → Bool
  | .sym _ => true
  | .row _ r => r.all (tyOk ·.2)
  | _ => false

def declErr {α : Type} (p : Pos) (decl : String) (lines : List String) : Except Error α :=
  throw (.check ⟨p, decl, none, .formal lines⟩)

/-- A sketch of a file of the formal kernel: sorts, arrow symbols between sorts and rows of them, and
laws of those forms; no host, data type, diagram, alias, definition or theorem inside it. -/
def checkFormalSketch (env : FChecked) (p : Pos) (sk : Sketch) : Except Error Unit := do
  let decl := s!"sketch {sk.name}"
  if sk.name == "Base" then declErr p decl ["Base is the category of objects: no sketch is named Base in a file of the formal kernel"]
  unless sk.host.isNone && sk.datas.isEmpty && sk.diagrams.isEmpty && sk.aliases.isEmpty && sk.defs.isEmpty && sk.theorems.isEmpty do
    declErr p decl ["a sketch of a file of the formal kernel has sorts, arrow symbols and laws; definitions and theorems are written over it"]
  for (n, a, b) in sk.ars do
    unless tyOk a && tyOk b do declErr p decl [s!"the arrow symbol {n} goes from {a.show} to {b.show}: in a file of the formal kernel an arrow symbol goes between sorts and rows of them"]
  for l in sk.laws do
    unless tmOk l.lhs && tmOk l.rhs && tyOk l.src && tyOk l.tgt do
      declErr p decl [s!"the law {l.name} uses a form that is not in a file of the formal kernel"]
  if sk.obs.contains "id" then declErr p decl ["id is not a sort's name in a file of the formal kernel: it is the identity functor"]
  for o in sk.obs ++ sk.ars.map (·.1) do
    if let some what := (env.functors.find? (·.name == o)).map (fun _ => "a functor") then
      declErr p decl [s!"{o}, a symbol of {sk.name}, is already {what}: a functor's name is not a sort, an arrow symbol or a model of any sketch"]

/-- A model of a file of the formal kernel: its images are sorts, rows and arrows of those forms. -/
def checkFormalModel (env : FChecked) (p : Pos) (m : Morphism) : Except Error Unit := do
  let decl := s!"model {m.name}"
  if m.name == "id" || m.name == "Base" then declErr p decl [s!"{m.name} is not a model's name in a file of the formal kernel: id is the identity functor, Base the category of objects"]
  if env.functors.any (·.name == m.name) then
    declErr p decl [s!"{m.name} is already a functor: a functor's name is not a sort, an arrow symbol or a model of any sketch"]
  unless m.ctx.isUnit do declErr p decl ["a model of a file of the formal kernel has its images in the empty context"]
  for (o, a) in m.obs do
    unless tyOk a do declErr p decl [s!"the image of {o} is {a.show}: a model of a file of the formal kernel sends a sort to a sort or a row of sorts, so that it is a functor between categories of models"]
  for (s, f) in m.ars do
    unless tmOk f do declErr p decl [s!"the image of {s} uses a form that is not in a file of the formal kernel"]

/-- The two ends of an item's type: functors from its context, one target. -/
def checkEnds (home : Name) (a b : Ob) : FM (Cat × Word × Word × Cat) := do
  let env := (← read).env
  let ctx := if home.isEmpty then ((inferDom env a).orElse fun _ => inferDom env b).getD .base else .models home
  let (wa, ca) ← checkFun ctx a
  let (wb, cb) ← checkFun ctx b
  unless ca == cb do
    ffail (posOfOb a) none [s!"the two ends go into different categories: {wa.show} into {ca.describe}, {wb.show} into {cb.describe}"]
  pure (ctx, wa, wb, ca)
where
  posOfOb : Ob → Pos
    | .name p _ | .app p _ _ | .row p _ _ | .tuple p _ | .exp p _ _ | .lim p _ _ => p

def FChecked.stated (e : FChecked) (home n : Name) : Bool :=
  e.thms.any (fun t => t.home == home && t.name == n) || ((e.c.sketch? home).map fun sk => sk.laws.any (·.name == n)).getD false

/-- A theorem between functors: two functors into the models of one sketch whose images of its sorts
are equal by form; it owes, for each arrow symbol, that its two images are equal. Its own equation is
not in scope while it is checked. -/
def checkFunctorTheorem (home n : Name) (mode : RuleMode) (sides : List Ar) (p : Pos) : FM FThm := do
  let env := (← read).env
  let [l, r] := sides
    | ffail p none ["a theorem between functors has two sides"]
  let (some lo, some ro) := (arToOb l, arToOb r)
    | ffail p none ["a theorem with no type is between functors: its sides are functor expressions (names, id, seq of those); a theorem between arrows gives its type, (-> F G)"]
  let ctx := if home.isEmpty then ((inferDom env lo).orElse fun _ => inferDom env ro).getD .base else .models home
  let (wl, cl) ← checkFun ctx lo
  let (wr, cr) ← checkFun ctx ro
  let .models t := cl
    | ffail p none [s!"a theorem between functors is between two functors into the models of one sketch: {wl.show} goes into {cl.describe}"]
  unless cl == cr do ffail p none [s!"the two sides go into different categories: {cl.describe} and {cr.describe}"]
  -- as stated, by the equations by form only: what the rewriting uses later
  let bare (x : FM (Word × Cat)) : FM (Word × Cat) := do
    let saved ← get
    let w ← withReader (fun c => { c with env := { c.env with eqns := [] } }) x
    set saved
    pure w
  let (l0, _) ← bare (checkFun ctx lo)
  let (r0, _) ← bare (checkFun ctx ro)
  for w in [wl, wr, l0, r0] do
    if w.head.isSome || w.atoms.any (fun | .free .. => true | _ => false) then
      ffail p none [s!"{w.show}: an equation between functors is between words of models and sorts, without a free functor or a row"]
  if l0.atoms.length == r0.atoms.length then
    ffail p none [s!"the two sides have the same length, {l0.atoms.length}: a stated equation between functors is used from its longer side to its shorter, and one with sides of equal length is refused for now"]
  let some tsk := env.c.sketch? t
    | ffail p none [s!"unknown sketch {t}"]
  for o in tsk.obs do
    let a ← comp wl (.ofAtoms [.sort t o])
    let b ← comp wr (.ofAtoms [.sort t o])
    unless a.beq b do
      ffail p none [s!"the images of the sort {o} are not equal by form:", s!"left:  {a.show}", s!"right: {b.show}"]
  let owes ← tsk.ars.mapM fun (σ, a, b) => do
    let (some wa, some wb) := ((tyWord t a).toOption, (tyWord t b).toOption)
      | ffail p none [s!"the type of {σ} is not of the formal kernel"]
    pure ({ sym := σ, lhs := .at wl (.sym t σ), rhs := .at wr (.sym t σ), src := ← comp wl wa, tgt := ← comp wl wb } : Owes)
  let (long, short) := if l0.atoms.length > r0.atoms.length then (l0, r0) else (r0, l0)
  let _ := (long, short)
  pure { home, name := n, ctx, mode, stmt := .functors wl wr t owes sides, deps := ← get }

def FChecked.addEqn (e : FChecked) (t : FThm) (l0 r0 : List Atom) : FChecked :=
  let (long, short) := if l0.length > r0.length then (l0, r0) else (r0, l0)
  { e with eqns := e.eqns ++ [{ home := t.home, name := t.name, long, short }] }

/-- One item over the sketch `home` (the empty name at the top level). -/
def checkFItem (env : FChecked) (home : Name) (item : Item) : Except Error FChecked := do
  let where_ := if home.isEmpty then "" else s!" over {home}"
  match item with
  | .defn p n vars c a b f => do
    let decl := s!"definition {n}{where_}"
    unless vars.isEmpty && c.isNone do declErr p decl ["a definition of the formal kernel lists no object variables and states no context: its context is that of its ends"]
    let ((d, deps)) ← runFM env decl p do
      let (ctx, wa, wb, cod) ← checkEnds home a b
      let homeName := match ctx with | .base => "" | .models s => s
      if (env.def? homeName n).isSome then ffail p none [s!"the definition {n} is already declared"]
      if let .models s := ctx then
        if ((env.c.sketch? s).map fun sk => (sk.ars.lookup n).isSome).getD false then
          ffail p none [s!"{n} is an arrow symbol of {s}"]
      let body ← inCat ctx (check f wa wb)
      pure ({ home := homeName, name := n, ctx, src := wa, tgt := wb, cod, body, written := f, deps := {} } : FDef)
    pure { env with defs := env.defs ++ [{ d with deps }], items := env.items ++ [.defn d.home n] }
  | .theorem p n mode vars ends sides => do
    let decl := s!"theorem {n}{where_}"
    unless vars.isEmpty do declErr p decl ["a theorem of the formal kernel lists no object variables"]
    match ends with
    | none =>
      unless mode == .forward do
        declErr p decl ["a theorem between functors is always used by what follows, from its longer side to its shorter: both and norule are for theorems between arrows"]
      let (t, deps) ← runFM env decl p (checkFunctorTheorem home n mode sides p)
      if env.stated t.home n then declErr p decl [s!"the law or theorem {n} is already declared"]
      -- the equation as stated, by the equations by form only, is used by what follows
      let bareEnv := { env with eqns := [] }
      let words ← sides.mapM fun s => do
        let some o := arToOb s | declErr p decl ["not a functor expression"]
        let ((w, _), _) ← runFM bareEnv decl p (checkFun t.ctx o)
        pure w.atoms
      let env := env.addEqn { t with deps } (words.headD []) (words.getLastD [])
      pure { env with thms := env.thms ++ [{ t with deps }], items := env.items ++ [.thm t.home n] }
    | some (a, b) =>
      let (t, deps) ← runFM env decl p do
        let (ctx, wa, wb, cod) ← checkEnds home a b
        let homeName := match ctx with | .base => "" | .models s => s
        if env.stated homeName n then ffail p none [s!"the law or theorem {n} is already declared"]
        let steps ← sides.mapM fun s => inCat ctx (check s wa wb)
        pure ({ home := homeName, name := n, ctx, mode, stmt := .arrows wa wb cod steps sides, deps := {} } : FThm)
      pure { env with thms := env.thms ++ [{ t with deps }], items := env.items ++ [.thm t.home n] }
  | .admit p n =>
    if env.thms.any (fun t => t.home == home && t.name == n) then
      pure { env with thms := env.thms.map fun t => if t.home == home && t.name == n then { t with admitted := true } else t }
    else if (env.def? home n).isSome then
      declErr p s!"admission of {n}{where_}" [s!"the definition {n} owes nothing of its own in a file of the formal kernel: there is nothing to admit"]
    else declErr p s!"admission of {n}{where_}" [s!"no theorem or definition {n}{where_} is stated before"]
  | item => declErr item.pos s!"over {home}" ["only def, theorem and admit are written over a sketch in a file of the formal kernel"]

/-- A functor, named. -/
def checkFunctorDecl (env : FChecked) (p : Pos) (n c d : Name) (body : Ob) : Except Error FChecked := do
  let decl := s!"functor {n}"
  if n == "id" || n == "Base" then declErr p decl [s!"{n} is not a functor's name"]
  if let some what := env.nameUse n then
    declErr p decl [s!"{n} is already {what}: a functor's name is not a sort, an arrow symbol or a model of any sketch"]
  let ((f, deps)) ← runFM env decl p do
    let dom ← checkCatName p c
    let cod ← checkCatName p d
    let (w, cod') ← checkFun dom body
    unless cod == cod' do ffail p none [s!"{body.show} goes from {dom.describe} into {cod'.describe}, not {cod.describe}"]
    pure ({ name := n, dom, cod, word := w, written := body, deps := {} } : FunctorD)
  let f := { f with deps }
  let freeOn := match f.word.head, f.word.atoms with
    | none, [.free sk _] => [sk]
    | _, _ => []
  pure { env with functors := env.functors ++ [f], c := { env.c with freeOn := env.c.freeOn ++ freeOn }, items := env.items ++ [.functor f] }

def FChecked.decl (env : FChecked) : Decl → Except Error FChecked
  | .functor p n c d body => checkFunctorDecl env p n c d body
  | .over p n items => do
    if !n.isEmpty && (env.c.sketch? n).isNone then declErr p s!"over {n}" [s!"unknown sketch {n}"]
    items.foldlM (fun e i => checkFItem e n i) env
  | d@(.sketch p n _) | d@(.extend p n _ _) => do
    let c ← checkDecl env.c d
    let some sk := c.sketch? n
      | declErr p s!"sketch {n}" ["not checked"]
    checkFormalSketch env p sk
    pure { env with c, items := env.items ++ [.decl d] }
  | d@(.model p n _ _ _ _ _) => do
    let c ← checkDecl env.c d
    let some m := c.morphisms.find? (·.name == n)
      | declErr p s!"model {n}" ["not checked"]
    checkFormalModel env p m
    pure { env with c, items := env.items ++ [.decl d] }
  | .data p n .. | .dataFree p n .. => declErr p s!"data type {n}" ["data types are not in a file of the formal kernel: a data type is a functor, (free T p) followed by a sort"]
  | .host p n .. => declErr p s!"host of {n}" ["hosts are not in a file of the formal kernel (lawvere run does not read its forms)"]
  | .eval p n _ => declErr p s!"eval over {n}" ["eval is not in a file of the formal kernel"]
  | .test p m _ _ => declErr p s!"test at {m}" ["test is not in a file of the formal kernel"]

def checkFormal (decls : List Decl) : Except Error FChecked := decls.foldlM FChecked.decl {}

def checkFormalSource (src : String) : Except Error FChecked :=
  match readDecls src with
  | .ok decls => checkFormal decls
  | .error e => .error (.read e)

/-- Whether a file is of the formal kernel by its declarations: it declares a functor. -/
def isFormal (decls : List Decl) : Bool := decls.any fun | .functor .. => true | _ => false

/-! ## What `lawvere check` prints -/

/-- A checked arrow in source form, a definition by its name. -/
partial def FTm.show : FTm → String
  | .id _ => "id"
  | .seq f g => form "seq" (parts (.seq f g) |>.map FTm.show)
  | .sym _ s => s
  | .defn _ d => d
  | .proj _ l => "." ++ l
  | .cone _ legs => form "tupling" (legs.map fun (l, t) => form l [t.show])
  | .inj _ l => l ++ "."
  | .case _ legs => form "cases" (legs.map fun (l, t) => form l [t.show])
  | .at f t => form "at" [f.show, t.show]
  | .map g t => form "map" [g.show, t.show]
  | .lift .. => "(lift …)"
where
  parts : FTm → List FTm
    | .seq f g => parts f ++ parts g
    | t => [t]

def FChecked.report (e : FChecked) : String :=
  let item : FItem → List String
    | .decl (.sketch _ n _) | .decl (.extend _ n _ _) => match e.c.sketch? n with
      | some sk => [sk.show] ++ (sk.laws.drop sk.inheritedLaws).map fun l => s!"; not decided: the law {l.name} of {sk.name} is stated, not proved"
      | none => []
    | .decl (.model _ n ..) => match e.c.morphisms.find? (·.name == n) with
      | some m => [m.show] ++ (e.c.obligations.filter (·.model == some n)).map fun o =>
          s!"; not decided: {n} owes the law {o.law} of {o.of}: {form "=" [o.lhs.show, o.rhs.show]} : {showEnds o.src.show o.tgt.show}"
      | none => []
    | .decl _ => []
    | .functor f => [form "functor" [f.name, showEnds f.dom.show f.cod.show, f.written.show], s!"; {f.name}: from {f.dom.describe} to {f.cod.describe}: {f.word.show}"]
    | .defn h n => match e.def? h n with
      | some d => [form "def" [n, showEnds d.src.show d.tgt.show, d.written.show] ++ (if d.admitted then " (admitted)" else ""),
          s!"; {declName h n}: in {d.ctx.describe}, into {d.cod.describe}"]
      | none => []
    | .thm h n => match e.thm? h n with
      | some t => match t.stmt with
        | .arrows a b cod _ written => [form "theorem" [n, showEnds a.show b.show, form "=" (written.map Ar.show)],
            s!"; {declName h n}: in {t.ctx.describe}, into {cod.describe}"]
        | .functors l r tsk owes written =>
          [form "theorem" [n, form "=" (written.map Ar.show)], s!"; {declName h n}: {l.show} and {r.show}, from {t.ctx.describe} to the models of {tsk}"]
            ++ owes.map fun o => s!"; not decided: {declName h n} owes {o.sym}: {form "=" [o.lhs.show, o.rhs.show]} : {showEnds o.src.show o.tgt.show}"
      | none => []
  "\n".intercalate (e.items.flatMap item)

end Lawvere.Lang.Formal
