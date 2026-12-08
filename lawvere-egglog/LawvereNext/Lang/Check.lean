import LawvereNext.Lang.Error
import LawvereNext.Lang.Parts

/-!
# The checker

A file is checked declaration by declaration. Object expressions are put in canonical form.
The ends of an arrow expression are found by unification: every sub-expression is given a
source and a target, unknown where nothing determines them yet; the typing rules equate them;
a projection whose source is not yet known, an injection whose target is not, and a name or a
numeral with several declarations that its ends do not yet tell apart, wait until they do. An
end still unknown when the declaration has been read is an error, never a guess.

Every expression is checked in a context, one more end to be found: the empty context of a
declaration, or the one it states; `run` and `sub` check their parts in contexts of their own,
and `at` its expression over the source of the model. A name declared in the empty context is
usable in any context, and the checked term records that weakening.

A host and a model are checked binding by binding; a data type extends its sketch; each law of
the source of a model, and each law of a hosted sketch, becomes an obligation.
-/

namespace Lawvere.Lang

/-- The end at which the row is: a projection has its record as source, an injection its
variant as target. A cone and a case have it at the other end. -/
def Former.memberEnd : Former → End
  | .record => .source
  | .variant => .target

/-! ## The checking monad -/

/-- A projection (`k` the record) or an injection (the variant) at `l`, met when its record or
variant `whole` was not yet known; `part` is its other end. -/
structure Pending where
  pos : Pos
  sub : String
  k : Former
  l : Name
  whole : PTy
  part : PTy

/-- What a name stands for: an arrow symbol, a definition of its home sketch, or a constructor
of a data type. -/
inductive Head where
  | sym (s : Name)
  | defn (home d : Name)
  | con (t c : Name)

/-- A declaration a name may stand for: its ends and its context, over its object variables. -/
structure Cand where
  head : Head
  vars : List Name
  dom : Ty
  cod : Ty
  ctx : Ty := .unit

/-- A name or a numeral from `a` to `b` with several declarations, each with its ends. -/
structure Choice where
  pos : Pos
  sub : String
  a : PTy
  b : PTy
  candidates : List Cand

inductive Waiting where
  | member (pd : Pending)
  | choice (c : Choice)

/-- What is read while one declaration is checked: what was declared before it, the sketch so
far, and the declaration, for messages. -/
structure Ctx where
  env : Checked
  sk : Sketch
  decl : String
  pos : Pos
  /-- The object variables the declaration lists: rigid while it is checked. -/
  vars : List Name := []
  /-- The context of the expression being checked. -/
  cx : PTy := Ty.unit.toPTy

/-- The unknowns of one declaration: how many, those solved, and what waits. -/
structure St where
  next : Nat := 0
  solved : List (Nat × PTy) := []
  pending : List Waiting := []

abbrev M := ReaderT Ctx (StateT St (Except Error))

def fail {α : Type} (p : Pos) (sub : Option String) (problem : Problem) : M α := do
  throw (.check ⟨p, (← read).decl, sub, problem⟩)

def run {α : Type} (env : Checked) (sk : Sketch) (decl : String) (p : Pos) (x : M α)
    (vars : List Name := []) : Except Error α :=
  (x.run { env, sk, decl, pos := p, vars }).run' {}

/-- `x` checked in the context `c`. -/
def inContext {α : Type} (c : PTy) (x : M α) : M α := withReader (fun ctx => { ctx with cx := c }) x

/-! ## Canonical object expressions -/

/-- The row in canonical order, code-point order of its names; or a name that occurs twice. -/
def canonical {α : Type} : List (Name × α) → Except Name (List (Name × α))
  | [] => pure []
  | e :: es => do insert e (← canonical es)
where
  insert (e : Name × α) : List (Name × α) → Except Name (List (Name × α))
    | [] => pure [e]
    | x :: xs =>
      if e.1 < x.1 then pure (e :: x :: xs)
      else if e.1 == x.1 then throw e.1
      else (x :: ·) <$> insert e xs

def canonicalM {α : Type} (p : Pos) (sub : String) (row : List (Name × α)) : M (List (Name × α)) :=
  match canonical row with
  | .ok row => pure row
  | .error l => fail p sub (.duplicateLabel l)

/-- The components of a tuple, labelled 1, 2, …. -/
def numbered {α : Type} (parts : List α) : List (Name × α) :=
  (List.range parts.length).map (fun i => toString (i + 1)) |>.zip parts

/-! ## Unification of ends -/

def fresh : M PTy := do
  let s ← get
  set { s with next := s.next + 1 }
  pure (.unknown s.next)

/-- The expression with its outermost unknown replaced as far as it is solved. -/
partial def head (a : PTy) : M PTy := do
  match a with
  | .unknown i =>
    match (← get).solved.lookup i with
    | some b => head b
    | none => pure a
  | _ => pure a

/-- The expression with every solved unknown replaced. -/
partial def resolve (a : PTy) : M PTy := do
  match ← head a with
  | .row k row => .row k <$> row.mapM fun (l, b) => do pure (l, ← resolve b)
  | .app t args => .app t <$> args.mapM resolve
  | .exp x y => .exp <$> resolve x <*> resolve y
  | b => pure b

partial def occurs (i : Nat) (a : PTy) : M Bool := do
  match ← head a with
  | .unknown j => pure (j == i)
  | .sym _ | .var _ | .dia .. => pure false
  | .app _ args => args.anyM (occurs i)
  | .row _ row => row.anyM fun (_, b) => occurs i b
  | .exp x y => do pure ((← occurs i x) || (← occurs i y))

/-- Make two object expressions equal by solving unknowns; false when they cannot be. Rows are
canonical, so they are compared entry by entry. -/
partial def unify (a b : PTy) : M Bool := do
  match ← head a, ← head b with
  | .unknown i, .unknown j => if i == j then pure true else solve i (.unknown j)
  | .unknown i, c | c, .unknown i => if ← occurs i c then pure false else solve i c
  | .sym x, .sym y | .var x, .var y => pure (x == y)
  | .app t as, .app u bs =>
    if t == u && as.length == bs.length then (as.zip bs).allM fun (c, d) => unify c d else pure false
  | .row k r, .row k' s =>
    if k == k' && r.map (·.1) == s.map (·.1) then (r.zip s).allM fun ((_, c), (_, d)) => unify c d
    else pure false
  | .exp x y, .exp z w => do pure ((← unify x z) && (← unify y w))
  | .dia k n vs es, .dia k' n' vs' es' => pure ((Ty.dia k n vs es).beq (.dia k' n' vs' es'))
  | _, _ => pure false
where
  solve (i : Nat) (c : PTy) : M Bool := do
    modify fun s => { s with solved := (i, c) :: s.solved }
    pure true

/-- The end `found` of the sub-expression `sub` must be the end `expected` where it stands. -/
def expect (p : Pos) (sub : String) (e : End) (expected found : PTy) : M Unit := do
  unless ← unify expected found do
    fail p sub (.mismatch e (← resolve expected) (← resolve found))

/-- The expression `n`, declared in the context `declared`, is used in the context here. -/
def expectContext (p : Pos) (n : String) (declared : PTy) : M Unit := do
  let here := (← read).cx
  unless ← unify here declared do
    fail p n (.wrongContext n (← resolve declared) (← resolve here))

/-! ## Arrow expressions -/

/-- The entries of the record or variant `whole`, which is the end `e` of `sub`; none while it is
unknown. -/
def entries (p : Pos) (sub : String) (e : End) (k : Former) (whole : PTy) :
    M (Option (List (Name × PTy))) := do
  match ← head whole with
  | .unknown _ => pure none
  | w =>
    match w.rowOf k with
    | some row => pure (some row)
    | none => fail p sub (.wrongShape e k (← resolve w))

/-- Decide a projection or an injection if its record or variant is known; false if not yet. It is
at a vertex of a limit or a colimit too: a leg of the diagram found from its end. -/
def member (pd : Pending) : M Bool := do
  let e := pd.k.memberEnd
  let found ← match ← head pd.whole with
    | .unknown _ => pure none
    | w => match w.membersOf pd.k with
      | some row => pure (some row)
      | none => fail pd.pos pd.sub (.wrongShape e pd.k (← resolve w))
  match found with
  | none => pure false
  | some row =>
    match row.lookup pd.l with
    | some a => expect pd.pos pd.sub e.other pd.part a; pure true
    | none => fail pd.pos pd.sub (.noLabel e pd.l (← resolve pd.whole))

/-- The ends and the context of a declaration at an instance: a new unknown for each of its
object variables. -/
def Cand.instance (c : Cand) : M (List PTy × PTy × PTy × PTy) := do
  let σ ← c.vars.mapM fun x => do pure (x, ← fresh)
  pure (σ.map (·.2), c.dom.instP σ, c.cod.instP σ, c.ctx.instP σ)

def Choice.ends (c : Choice) : List (Ty × Ty) := c.candidates.map fun k => (k.dom, k.cod)

/-- Decide a name with several declarations if its ends fit exactly one; false if they fit more
than one. Each is tried and undone, then the one that fits is kept. -/
def choose (c : Choice) : M Bool := do
  let fits ← c.candidates.filterM fun cand => do
    let s ← get
    let (_, dom, cod, _) ← cand.instance
    let source ← unify c.a dom
    let target ← unify c.b cod
    set s
    pure (source && target)
  match fits with
  | [cand] =>
    let (_, dom, cod, _) ← cand.instance
    let _ ← unify c.a dom
    let _ ← unify c.b cod
    pure true
  | [] => fail c.pos c.sub (.choice false (← resolve c.a) (← resolve c.b) c.ends)
  | _ => pure false

def decideOrWait (w : Waiting) : M Unit := do
  let decided ← match w with
    | .member pd => member pd
    | .choice c => choose c
  unless decided do
    modify fun s => { s with pending := w :: s.pending }

/-- The definitions a sketch sees, with the sketch each is made in: its own, then those of the
sketch it extends. -/
partial def Checked.defsOf (env : Checked) (sk : Sketch) : List (Name × Def) :=
  sk.defs.map (sk.name, ·) ++ (match sk.parent.bind env.sketch? with
    | some p => env.defsOf p
    | none => [])

/-- The sketch an object symbol or (`isAr`) an arrow symbol of the sketch is declared in: an
extension has the symbols of the sketch it extends. An object and an arrow of one name are apart. -/
partial def Checked.homeOf (env : Checked) (sk : Sketch) (s : Name) (isAr : Bool) : Name :=
  match sk.parent.bind env.sketch? with
  | some p => if (if isAr then (p.ars.lookup s).isSome else p.obs.contains s) then env.homeOf p s isAr else sk.name
  | none => sk.name

/-- Every declaration the name `n` may stand for in the sketch: an arrow symbol, a definition
the sketch sees, a constructor of a data type of the sketch, under `c` or `D.c`, a definition
of the top level, or a constructor of a data type of the file, at every instance. Two
declarations of one name never have one target: only constructors share names, and each goes
into an object its data type defines. -/
def candidates (env : Checked) (sk : Sketch) (n : Name) : List Cand :=
  (sk.ars.lookup n).toList.map (fun (dom, cod) => ⟨.sym n, [], dom, cod, .unit⟩)
    ++ ((env.defsOf sk).filter (·.2.name == n)).map (fun (home, d) => ⟨.defn home n, d.vars, d.src, d.tgt, d.ctx⟩)
    ++ sk.datas.flatMap (fun d => d.ctors.filterMap fun (c, dom, cod) =>
      if n == c || n == d.symbol c then some ⟨.sym (d.symbol c), [], dom, cod, .unit⟩ else none)
    ++ (if sk.name.isEmpty then [] else
        (((env.sketch? "").map (·.defs)).getD []).filterMap fun d =>
          if d.name == n then some ⟨.defn "" n, d.vars, d.src, d.tgt, d.ctx⟩ else none)
    ++ env.datas.flatMap (fun d => d.ctors.filterMap fun (c, dom) =>
      if n == c || n == d.name ++ "." ++ c then some ⟨.con d.name c, d.params, dom, d.self, .unit⟩ else none)
    -- a data type free on a sketch: its constructors by their full names only
    ++ env.fdatas.flatMap fun d => d.ctors.filterMap fun (c, dom, cod) =>
      if n == d.name ++ "." ++ c then some ⟨.con d.name c, d.params, dom, cod, .unit⟩ else none

/-- The ends of the legs, in canonical order, of a cone (`k` the record) against its target or of
a case (the variant) against its source, `whole`: the row's entries when it is known, and exactly
the legs' labels are required; new unknowns when it is not. -/
def legEnds (p : Pos) (sub : String) (k : Former) (whole : PTy) (legs : List (Name × Ar)) :
    M (List PTy) := do
  let e := k.memberEnd.other
  let ls := legs.map (·.1)
  if let .dia .. ← head whole then
    fail p sub (.diagram [s!"the {e.show} is {(← resolve whole).show}, of a diagram with edges",
      s!"its {if k == .record then "cone" else "cocone"} is written (mediate ({if k == .record then "cone" else "cocone"} D (l f) …)), which owes the equations of the edges"])
  match ← entries p sub e k whole with
  | none =>
    let parts ← ls.mapM fun _ => fresh
    let _ ← unify whole (.row k (ls.zip parts))
    pure parts
  | some row =>
    let rs := row.map (·.1)
    if rs == ls then pure (row.map (·.2))
    else fail p sub (.labels e (rs.filter (!ls.contains ·)) (ls.filter (!rs.contains ·)) (← resolve whole))

/-- Decide what waits, until nothing more can be decided; what is left over has an end that
nothing determines. -/
partial def settle : M Unit := do
  let waiting := (← get).pending
  modify fun s => { s with pending := [] }
  waiting.reverse.forM decideOrWait
  match (← get).pending with
  | [] => pure ()
  | left@(w :: _) =>
    if left.length < waiting.length then settle
    else match w with
      | .member pd => fail pd.pos pd.sub (.undetermined pd.k.memberEnd)
      | .choice c => fail c.pos c.sub (.choice true (← resolve c.a) (← resolve c.b) c.ends)

/-- An end of `sub`, fully known; or the error that it is not. -/
def known (sub : String) (e : End) (a : PTy) : M Ty := do
  match (← resolve a).toTy? with
  | some b => pure b
  | none => fail (← read).pos sub (.undetermined e)

/-- The name `n` from `a` to `b`, resolved to the first of the declarations that has these
ends at an instance; a definition at that instance. -/
def pick (n : Name) (a b : Ty) : List Cand → M (Tm Ty)
  | [] => pure (.sym n a b)
  | c :: rest => do
    let s ← get
    let (inst, dom, cod, _) ← c.instance
    let source ← unify a.toPTy dom
    let target ← unify b.toPTy cod
    if source && target then
      match c.head with
      | .sym s => pure (.sym s a b)
      | .defn home d => do pure (.defn home d (← inst.mapM (known n .source)) a b)
      | .con t k => pure (.con t k a b)
    else
      set s
      pick n a b rest

/-- An arrow of the empty context used in the context `c`. -/
def weakenTo (c : Ty) (f : Tm Ty) : Tm Ty := if c.isUnit then f else .wk c f

/-- The legs of a cone (a cocone, `back`) at every vertex, in canonical order: those given, and
along the edges the forest rule uses, the leg there followed by the edge (the edge followed by it),
the edge weakened into the context `c`. -/
def Diagram.fill (d : Diagram) (c : Ty) (back : Bool) (given : List (Name × Tm Ty)) : List (Name × Tm Ty) :=
  let (used, _) := d.forest (given.map (·.1)) back
  let all := used.foldl (init := given) fun acc (i, to_, from_) =>
    match acc.lookup from_, d.edges[i]? with
    | some f, some (_, _, e) => acc ++ [(to_, if back then .seq (weakenTo c e) f else .seq f (weakenTo c e))]
    | _, _ => acc
  d.vertices.filterMap fun (l, _) => (all.lookup l).map ((l, ·))

/-- The checked expression with every end known, and every name resolved to the declaration
with its ends. A weakening into the empty context is no weakening. -/
partial def finish (f : Tm PTy) : M (Tm Ty) := do
  let src := known f.show .source
  let tgt := known f.show .target
  let legs (legs : List (Name × Tm PTy)) := legs.mapM fun (l, g) => (l, ·) <$> finish g
  match f with
  | .id a => .id <$> src a
  | .seq g h => .seq <$> finish g <*> finish h
  | .sym n a b => do
    let ctx ← read
    pick n (← src a) (← tgt b) (candidates ctx.env ctx.sk n)
  | .defn home d inst a b => .defn home d <$> inst.mapM (known d .source) <*> src a <*> tgt b
  | .proj l a b => .proj l <$> src a <*> tgt b
  | .inj l a b => .inj l <$> src a <*> tgt b
  | .cone a b ls => .cone <$> src a <*> tgt b <*> legs ls
  | .case a b ls => .case <$> src a <*> tgt b <*> legs ls
  | .lit n a b => .lit n <$> src a <*> tgt b
  | .fold d a b ls => .fold d <$> src a <*> tgt b <*> legs ls
  | .map t a b fs => .map t <$> src a <*> tgt b <*> fs.mapM finish
  | .at m sk g e obs ars w body a b => do
    let ctx := known f.show .source
    -- The expression is one of the source sketch, its names resolved there: only its ends are
    -- finished here. So are the images of a model declared before, resolved in its target; those
    -- of a model in place are this expression's own.
    let resolved (t : Tm PTy) : M (Tm Ty) := t.mapEndsM (known f.show .source)
    let ars ← if m.isEmpty then legs ars else ars.mapM fun (s, x) => (s, ·) <$> resolved x
    pure (.at m sk (← ctx g) (← ctx e) (← obs.mapM fun (o, x) => (o, ·) <$> ctx x) ars w
      (← resolved body) (← src a) (← tgt b))
  | .ask a b => .ask <$> src a <*> tgt b
  | .run a b g => .run <$> src a <*> tgt b <*> finish g
  | .sub u g => .sub <$> finish u <*> finish g
  | .wk c g => do
    let c ← known f.show .source c
    if c.isUnit then finish g else .wk c <$> finish g
  | .curry a b g => .curry <$> src a <*> tgt b <*> finish g
  | .ev a b => .ev <$> src a <*> tgt b
  | .con t c a b => .con t c <$> src a <*> tgt b
  | .leg k d l a b => .leg k d l <$> src a <*> tgt b
  | .split g a b => .split <$> finish g <*> src a <*> tgt b
  | .foldM d k a b => .foldM d <$> k.mapM (known f.show .source) <*> src a <*> tgt b
  | .atM k sk body a b => do
    pure (.atM (← k.mapM (known f.show .source)) sk (← body.mapEndsM (known f.show .source)) (← src a) (← tgt b))
  | .mediate k d given c ls a b => do
    let (a, b) := (← src a, ← tgt b)
    let c ← known f.show .source c
    let some dg := (if k == .record then b else a).diagram? k
      | fail (← read).pos f.show (.diagram ["a mediating arrow of no diagram"])
    pure (.mediate k d given c (dg.fill c (k == .variant) (← legs ls)) a b)

/-- The object expression with expressions put for object symbols. -/
partial def PTy.substSym (σ : List (Name × Ty)) : PTy → PTy
  | .sym o => ((σ.lookup o).map Ty.toPTy).getD (.sym o)
  | .app t args => .app t (args.map (PTy.substSym σ))
  | .row k r => .row k (r.map fun (l, a) => (l, a.substSym σ))
  | .exp a b => .exp (a.substSym σ) (b.substSym σ)
  | .dia k n vs es => ((Ty.dia k n vs es).subst σ).toPTy
  | a => a

/-- The term `t`, of the sketch `src` in the context `e`, at the model `m` whose arrows are in the
context `gam`: in the current context, which is `gam` when `e` is the empty context, the image of
`e` when `gam` is, and their pair otherwise. With both empty it is a base arrow, usable in any
context. -/
def atModel (p : Pos) (shown : String) (m src : Name) (gam e : Ty) (obs : List (Name × Ty))
    (ars : List (Name × Tm PTy)) (written : List Name) (t : Tm PTy) (a b : PTy) : M (Tm PTy) := do
  expect p shown .source a (t.src.substSym obs)
  expect p shown .target b (t.tgt.substSym obs)
  let whole := Tm.at m src gam.toPTy e.toPTy (obs.map fun (o, x) => (o, x.toPTy)) ars written t a b
  let image := (e.subst obs).toPTy
  match gam.isUnit, e.isUnit with
  | true, true => pure (.wk (← read).cx whole)
  | false, true => do expectContext p shown gam.toPTy; pure whole
  | true, false => do expectContext p shown image; pure whole
  | false, false => do expectContext p shown (.row .record [("1", gam.toPTy), ("2", image)]); pure whole

/-- The name `n` from `a` to `b`: a declaration of the empty context is weakened into the
current one; one of another context must be in this one. -/
def checkName (p : Pos) (n : Name) (a b : PTy) : M (Tm PTy) := do
  let ctx ← read
  match candidates ctx.env ctx.sk n with
  | [] => fail p none (.unknownArrow n)
  | [c] =>
    let (_, dom, cod, cx) ← c.instance
    expect p n .source a dom
    expect p n .target b cod
    if c.ctx.isUnit then pure (.wk ctx.cx (.sym n a b))
    else do expectContext p n cx; pure (.sym n a b)
  | cs => do
    -- Only names of the empty context share a name: constructors, and what they are told from.
    if cs.any (!·.ctx.isUnit) then
      fail p n (.unsupported s!"{n} has several declarations and one of them is in a context: give the others other names")
    decideOrWait (.choice ⟨p, n, a, b, cs⟩)
    pure (.wk ctx.cx (.sym n a b))

/-! ## What cones owe, and diagrams at a model -/

/-- An equation that a cone or a cocone owes: which edge of which, and the equation as a law of
the empty context (from the pair of the context and the source when the cone is in a context). -/
structure Owed where
  what : String
  law : Law
  /-- The mediating arrow whose cone or cocone owes it. -/
  cone : Tm Ty

/-- What the cone or cocone of a mediating arrow owes: for each edge the forest rule does not
use, `(seq f_s e) = f_t` for a cone, `(seq e f_t) = f_s` for a cocone. -/
def owedBy (k : Former) (shown : String) (given : List Name) (cx : Ty) (legs : List (Name × Tm Ty)) (a b : Ty) : List Owed :=
  match (if k == .record then b else a).diagram? k with
  | none => []
  | some dg =>
    let (used, _) := dg.forest given (k == .variant)
    let vertex (l : Name) : Ty := (dg.vertices.lookup l).getD .unit
    let leg (l : Name) : Tm Ty := (legs.lookup l).getD default
    dg.edges.zipIdx.filterMap fun ((x, y, e), i) =>
      if used.any (·.1 == i) then none
      else
        let (src, tgt, lhs, rhs) : Ty × Ty × Tm Ty × Tm Ty :=
          if k == .record then (a, vertex y, .seq (leg x) (weakenTo cx e), leg y)
          else (vertex x, b, .seq (weakenTo cx e) (leg y), leg x)
        let kind := if k == .record then "cone" else "cocone"
        let name := s!"{kind}-{x}-{y}"
        let law : Law := if cx.isUnit then { name, src, tgt, lhs, rhs }
          else
            let s' := Ty.pair cx src
            { name, src := s', tgt, lhs := .run s' tgt lhs, rhs := .run s' tgt rhs }
        some ⟨s!"the {kind} over {shown}, (edge {x} {y} {e.show})", law, .mediate k shown given cx legs a b⟩

/-- Everything the cones and cocones of the expression owe, inner ones first. The expression of
`at` a model declared before is of another sketch and holds none (the checker refuses one). -/
def Tm.owed (t : Tm Ty) : List Owed := t.ownSummary fun
  | .mediate k d given cx legs a b => owedBy k d given cx legs a b
  | _ => []

/-- The mediating arrows of cones and cocones over diagrams with edges in the expression, inner
ones first: each is admitted with the declaration it is in. -/
def Tm.cones (t : Tm Ty) : List (Tm Ty) := t.ownSummary fun
  | f@(.mediate .record _ _ _ _ _ (.dia ..)) | f@(.mediate .variant _ _ _ _ (.dia ..) _) => [f]
  | _ => []

/-- The definitions, by home sketch and name, that the sites use. -/
def Site.defRefs (roots : List Site) : List (Name × Name) :=
  ((Site.uses roots).filterMap fun | .defn h d _ _ _ => some (h, d) | _ => none).eraseDups

/-- The objects a definition is declared at: its context, source and target. -/
def Def.ends (d : Def) : List Ty := [d.ctx, d.src, d.tgt]

/-- A definition holding a cone or cocone that owes something, of a sketch with a law placed before
it, among those the sites reach, what they name among them, and what those name in turn, through bodies, ends and
contexts. -/
def Checked.owingAmong (env : Checked) (roots : List Site) : Option (Name × Name) :=
  (Site.universe env (fun _ => true) roots).findSome? fun
    | ⟨h, .defn d⟩ =>
      -- only a sketch's laws make what a cone owes hold at fewer models than every one, and only
      -- those placed before it are in the theory its debts are proved in
      if ((env.sketch? h).map (·.laws.any (·.seq < d.seq))).getD false && !d.body.owed.isEmpty then some (h, d.name)
      else none
    | _ => none

/-- A definition that holds only at its sketch's own symbols: holding or reaching a cone that owes
something, proved from laws of its sketch. -/
def Checked.lawDependent (env : Checked) (sk : Sketch) (d : Def) : Bool :=
  (env.owingAmong [⟨sk.name, .defn d⟩]).isSome

/-- A use of a definition at a model declared before, of a sketch with laws, where the definition
(or one it uses) holds a cone that owes something: what it owes was proved from the laws of the
sketch, which the model is not proved to satisfy (they are tested on samples), so its mediating
arrow there has no admission. The model, and the definition. -/
def Checked.unadmittedSite (env : Checked) : Tm Ty → Option (Name × Name × Name)
  | .at m src _ e _ _ _ g _ _ =>
    if m.isEmpty || ((env.sketch? src).map (·.laws.isEmpty)).getD true then none
    else (env.owingAmong [⟨src, .tm g⟩, ⟨src, .ty e⟩]).map fun (h, d) => (m, h, d)
  | _ => none

/-- Such a use anywhere the sites reach: in them, in the images of the models they are at, in the
edges of their objects' diagrams. -/
def Checked.unadmittedAt (env : Checked) (roots : List Site) : Option (Name × Name × Name) :=
  (Site.uses roots).findSome? env.unadmittedSite

/-- Whether the expression reads the context it is checked in: through `ask`, or a name or an `at`
of that context, which the checker does not weaken. Only its form matters, not its ends. -/
def Tm.readsCx {τ : Type} [Inhabited τ] (t : Tm τ) : Bool :=
  (t.mapEnds fun _ => Ty.unit).readsWith fun
    | .ask .. | .sym .. | .defn .. | .at .. => true
    | _ => false

/-- Whether a site moves with a model of a sketch whose ancestry is `homes`: an arrow symbol `syms`
sends elsewhere, read in one of those sketches, or a definition made in one of `defs`, which
takes their symbols. -/
def Site.movedBy (syms homes defs : List Name) (s : Site) : Bool :=
  match s.tm? with
  | some (.sym x _ _) => homes.contains s.sk && syms.contains x
  | some (.defn h _ _ _ _) => defs.contains h
  | _ => false

/-- Whether anything an edge of the diagram at the site reaches, as written, satisfies `p`. -/
def Site.edgesReach (env : Checked) (p : Site → Bool) (s : Site) : Bool :=
  (s.children env).any fun (v, e) => v == .edge && (Site.universe env Via.written [e]).any p

/-- The sketch and those it extends. -/
partial def Checked.ancestry (env : Checked) (sk : Sketch) : List Name :=
  sk.name :: ((sk.parent.bind env.sketch?).map env.ancestry).getD []

/-- At a model of `src` moving the object symbols `obs` and the arrow symbols `ars`, the ends of
the expression must not hold a diagram whose edges reach what the model moves: that would be a
diagram translated along the model, which is not in the prototype at the ends of `at`. And no
edge of a diagram the expression reaches, through what it names, may reach a symbol whose image
reads the context (`reading`): an edge is an arrow of the empty context. -/
def refuseAtModel (p : Pos) (shown : String) (src : Sketch) (obs ars reading : List Name) (ends : List Ty) (t : Tm Ty) :
    M Unit := do
  let ctx ← read
  let env := ctx.env.withSketch ctx.sk
  let homes := env.ancestry src
  let ends := ends.map fun a => (⟨src.name, .ty a⟩ : Site)
  -- the first diagram among the sites whose edges reach what `p` asks
  let diagram (follow : Via → Bool) (roots : List Site) (p : Site → Bool) : Option Diagram :=
    (Site.universe env follow roots).findSome? fun s => if s.edgesReach env p then s.diagram? else none
  let moved := Site.movedBy ars homes (if obs.isEmpty && ars.isEmpty then [] else homes)
  if let some d := diagram Via.written ends moved then
    fail p shown (.diagram [s!"its ends hold the diagram {d.show}, whose edges use symbols of {src.name} that the model sends elsewhere",
      "a diagram at a model is not in the prototype at the ends of at"])
  if !reading.isEmpty then
    -- A symbol of another sketch, or anything at a model, in an edge may be one of these images
    -- through a model in between: such an edge is refused too.
    let anySymbol (s : Site) : Bool := match s.tm? with
      | some (.sym ..) | some (.at ..) => true
      | some (.defn h _ _ _ _) => ((env.sketch? h).map fun sk => !sk.ars.isEmpty).getD false
      | _ => false
    if let some d := diagram (fun _ => true) (⟨src.name, .tm t⟩ :: ends) fun s => s.movedBy reading homes homes || anySymbol s then
      fail p shown (.diagram [s!"an edge of {d.show} uses a symbol whose image here reads the context",
        "an edge is an arrow of the empty context"])

/-- The checked expression of the sketch `src`, on its own, in a context found from it: the
empty one if nothing in it reads a context. -/
def checkElsewhere (src : Sketch) (what : String) (p : Pos) (g : M (Tm PTy)) : M (Tm Ty × Ty) := do
  let ctx ← read
  let whole : M (Tm Ty × Ty) := do
    let e ← fresh
    let t ← inContext e g
    settle
    if let .unknown _ ← head e then
      let _ ← unify e Ty.unit.toPTy
    pure (← finish t, ← known what .source e)
  match run ctx.env src s!"{ctx.decl}, in {what}" p whole with
  | .ok r => pure r
  | .error e => throw e

/-- A diagram declared in the sketch, in the one it extends, or at the top level. -/
partial def Checked.diagramOf (env : Checked) (sk : Sketch) (n : Name) : Option Diagram :=
  (sk.diagrams.find? (·.name == n))
    <|> (sk.parent.bind env.sketch?).bind (env.diagramOf · n)
    <|> (if sk.name.isEmpty then none else (env.sketch? "").bind fun top => top.diagrams.find? (·.name == n))

mutual

/-- The canonical form of an object expression: names resolved, aliases expanded, rows ordered. -/
partial def resolveOb (a : Ob) : M Ty :=
  match a with
  | .name p n => do
    let ctx ← read
    let sk := ctx.sk
    if ctx.vars.contains n then pure (.var n)
    else if sk.obs.contains n || (sk.dataOf n).isSome then pure (.sym n)
    -- An alias made at the top level stands for its expression in every sketch.
    else match sk.aliases.lookup n <|> (ctx.env.sketch? "").bind (·.aliases.lookup n),
        ((ctx.env.datas.find? (·.name == n)).map (·.params)) <|> ((ctx.env.fdatas.find? (·.name == n)).map (·.params)) with
      | some b, _ => pure b
      | none, some params =>
        if params.isEmpty then pure (.app n []) else fail p none (.dataArity n params.length 0)
      | none, none => fail p none (.unknownObject n)
  | .app p n args => do
    let env := (← read).env
    let some params := ((env.datas.find? (·.name == n)).map (·.params)) <|> ((env.fdatas.find? (·.name == n)).map (·.params))
      | fail p none (.unknownObject n)
    unless params.length == args.length do
      fail p none (.dataArity n params.length args.length)
    .app n <$> args.mapM resolveOb
  | .row p k row => do .row k <$> canonicalM p a.show (← row.mapM fun (l, b) => do pure (l, ← resolveOb b))
  | .tuple p parts => do .row .record <$> canonicalM p a.show (numbered (← parts.mapM resolveOb))
  | .exp _ x y => do pure (.exp (← resolveOb x) (← resolveOb y))
  | .lim p k d => do pure ((← resolveDia p d).ob k)

/-- A diagram: one declared by `dia` in the sketch, the one it extends or at the top level, or one
written in place, checked. -/
partial def resolveDia (_p : Pos) : DiaRef → M Diagram
  | .name q n => do
    let ctx ← read
    match ctx.env.diagramOf ctx.sk n with
    | some d => pure d
    | none => fail q none (.unknownDiagram n)
  | .inline q vs es => checkDia q "" vs es

/-- The vertices and edges of a diagram: the vertices' objects resolved, with no object variable;
each edge an arrow of the empty context between its vertices' objects, checked on its own. -/
partial def checkDia (p : Pos) (name : Name) (vs : List (Pos × Name × Ob)) (es : List (Pos × Name × Name × Ar)) :
    M Diagram := do
  let shown := if name.isEmpty then "a diagram" else s!"the diagram {name}"
  let vertices ← canonicalM p shown (← vs.mapM fun (_, l, a) => do pure (l, ← resolveOb a))
  if let some (l, _) := vertices.find? (·.2.hasVar) then
    fail p shown (.diagram [s!"the vertex {l} mentions an object variable",
      "a diagram is closed: declare it over a sketch, whose object symbols stand for its parameters"])
  let edges ← es.mapM fun (q, x, y, e) => do
    let some a := vertices.lookup x
      | fail q shown (.diagram [s!"the edge from {x} to {y}: {x} is not a vertex"])
    let some b := vertices.lookup y
      | fail q shown (.diagram [s!"the edge from {x} to {y}: {y} is not a vertex"])
    let f ← checkClosed s!"the edge from {x} to {y}" q e (some (a, b))
    unless f.owed.isEmpty do
      fail q shown (.diagram ["an edge holds a cone or cocone that owes its edges: write it in a definition"])
    pure (x, y, f)
  pure ⟨name, vertices, edges⟩

/-- An arrow of the empty context, checked on its own in this sketch, its ends found from it and
from those given: an edge of a diagram, or the arrow a split tests. -/
partial def checkClosed (what : String) (p : Pos) (e : Ar) (ends : Option (Ty × Ty)) : M (Tm Ty) := do
  let ctx ← read
  match run ctx.env ctx.sk s!"{ctx.decl}, in {what}" p
      (inContext Ty.unit.toPTy (do
        let (a, b) ← match ends with
          | some (a, b) => pure (a.toPTy, b.toPTy)
          | none => do pure (← fresh, ← fresh)
        let f ← checkAr e a b; settle; finish f)) with
  | .ok f => pure f
  | .error err => throw err


/-- Check `f` from `a` to `b`, either of which may be unknown, by the rules of SYNTAX.md. -/
partial def checkAr (f : Ar) (a b : PTy) : M (Tm PTy) :=
  match f with
  | .id p | .seq p [] => do
    expect p f.show .target b a
    pure (.id a)
  | .seq _ [g] => checkAr g a b
  | .seq p (g :: gs) => do
    let mid ← fresh
    pure (.seq (← checkAr g a mid) (← checkAr (.seq p gs) mid b))
  | .name p n => checkName p n a b
  | .lit p n => do
    -- A numeral is the host's constant at an object bound to Int: one of them, like a name
    -- with one declaration at each.
    let ints := match (← read).sk.host with
      | some h => h.obs.filterMap fun (o, t) => if t == "Int" then some o else none
      | none => []
    expect p f.show .source a Ty.unit.toPTy
    match ints with
    | [] => fail p f.show .numeral
    | [o] => expect p f.show .target b (.sym o)
    | os => decideOrWait (.choice ⟨p, f.show, a, b, os.map fun o => ⟨.sym f.show, [], .unit, .sym o, .unit⟩⟩)
    pure (.wk (← read).cx (.lit n a b))
  | .proj p l => do
    decideOrWait (.member ⟨p, f.show, .record, l, a, b⟩)
    pure (.proj l a b)
  | .inj p l => do
    decideOrWait (.member ⟨p, f.show, .variant, l, b, a⟩)
    pure (.inj l a b)
  | .cone p legs => do
    let legs ← canonicalM p f.show legs
    let parts ← legEnds p f.show .record b legs
    pure (.cone a b (← (legs.zip parts).mapM fun ((l, g), c) => do pure (l, ← checkAr g a c)))
  | .case p legs => do
    let legs ← canonicalM p f.show legs
    let parts ← legEnds p f.show .variant a legs
    pure (.case a b (← (legs.zip parts).mapM fun ((l, g), c) => do pure (l, ← checkAr g c b)))
  | .source p c g => do
    expect p f.show .source a (← resolveOb c).toPTy
    checkAr g a b
  | .target p c g => do
    expect p f.show .target b (← resolveOb c).toPTy
    checkAr g a b
  | .ask p => do
    expect p f.show .target b (← read).cx
    pure (.ask a b)
  | .run p g => do
    let e ← fresh
    let x ← fresh
    expect p f.show .source a (.row .record [("1", e), ("2", x)])
    pure (.wk (← read).cx (.run a b (← inContext e (checkAr g x b))))
  | .sub _ u g => do
    let e ← fresh
    let u ← inContext Ty.unit.toPTy (checkAr u (← read).cx e)
    pure (.sub u (← inContext e (checkAr g a b)))
  | .curry p g => do
    let x ← fresh
    let y ← fresh
    expect p f.show .target b (.exp x y)
    pure (.curry a b (← checkAr g (.row .record [("1", a), ("2", x)]) y))
  | .ev p => do
    let x ← fresh
    let y ← fresh
    expect p f.show .source a (.row .record [("1", .exp x y), ("2", x)])
    expect p f.show .target b y
    pure (.ev a b)
  | .map p n fs => do
    let some d := (← read).env.datas.find? (·.name == n)
      | fail p f.show (.unknownData n)
    unless fs.length == d.params.length do
      fail p f.show (.dataArity n d.params.length fs.length)
    let xs ← d.params.mapM fun _ => fresh
    let ys ← d.params.mapM fun _ => fresh
    expect p f.show .source a (.app n xs)
    expect p f.show .target b (.app n ys)
    pure (.map n a b (← (fs.zip (xs.zip ys)).mapM fun (g, x, y) => checkAr g x y))
  | .foldAlg p n alg => do
    if let some fd := (← read).env.fdatas.find? (·.name == n) then
      let some k := alg.toMExp?
        | fail p f.show (.unsupported s!"{n} is free on {fd.free}: its fold is at a model, (fold {n} K), not at an algebra")
      return ← checkFoldM p f.show fd k a b
    let some d := (← read).env.datas.find? (·.name == n)
      | fail p f.show (.unknownData n)
    let σ ← d.params.mapM fun x => do pure (x, ← fresh)
    expect p f.show .source a (.app n (σ.map (·.2)))
    -- The algebra goes from the body of the data type with the target in its place.
    let atB (dom : Ty) : PTy := dom.instP σ (some (n, b))
    let base := PTy.row .variant (d.ctors.map fun (c, dom) => (c, atB dom))
    let legs := match ← checkAr alg base b with
      | .case _ _ legs => legs
      | alg => d.ctors.map fun (c, dom) => (c, .seq (.inj c (atB dom) base) alg)
    pure (.fold n a b legs)
  | .fold p n legs => do
    let ctx ← read
    if let some fd := ctx.env.fdatas.find? (·.name == n) then
      fail p f.show (.unsupported s!"{fd.name} is free on {fd.free}: its fold is at a model, (fold {n} K), not by legs")
    if let (none, some d) := (ctx.sk.dataOf n, ctx.env.datas.find? (·.name == n)) then
      let legs ← canonicalM p f.show legs
      let ls := legs.map (·.1)
      let cs := d.ctors.map (·.1)
      unless ls == cs do
        fail p f.show (.foldLegs d.name (cs.filter (!ls.contains ·)) (ls.filter (!cs.contains ·)))
      let σ ← d.params.mapM fun x => do pure (x, ← fresh)
      expect p f.show .source a (.app n (σ.map (·.2)))
      let legs ← (legs.zip d.ctors).mapM fun ((c, g), (_, dom)) => do
        pure (c, ← checkAr g (dom.instP σ (some (n, b))) b)
      return .fold n a b legs
    let some d := ctx.sk.dataOf n
      | fail p f.show (.unknownData n)
    let legs ← canonicalM p f.show legs
    let ls := legs.map (·.1)
    let cs := d.ctors.map (·.1)
    unless ls == cs do
      fail p f.show (.foldLegs d.name (cs.filter (!ls.contains ·)) (ls.filter (!cs.contains ·)))
    -- One target for each object the data type defines; the legs have it in place of the object.
    let targets ← d.sorts.mapM fun (_, o) => do pure (o, ← fresh)
    expect p f.show .source a (.sym n)
    expect p f.show .target b ((targets.lookup n).getD (.sym n))
    let legs ← (legs.zip d.ctors).mapM fun ((c, g), (_, dom, cod)) => do
      pure (c, ← checkAr g (dom.substP targets) (cod.substP targets))
    pure (.fold n a b legs)
  | .along p m g => do
    let ctx ← read
    let some mor := ctx.env.morphisms.find? (·.name == m)
      | fail p none (.unknownMorphism m)
    unless mor.tgt == ctx.sk.name do
      fail p f.show (.wrongTarget m mor.tgt ctx.sk.name)
    let some src := ctx.env.sketch? mor.src
      | fail p none (.unknownSketch mor.src)
    -- The expression is one of the source sketch, checked there on its own.
    let (t, e) ← checkElsewhere src s!"the expression of {mor.src} at {m}" p (do checkAr g (← fresh) (← fresh))
    unless t.owed.isEmpty do
      fail p f.show (.diagram ["a cone or cocone at a model is written in a definition of the model's source, which owes its edges there"])
    let reading := if mor.ctx.isUnit then [] else (mor.ars.filter (·.2.readsCx)).map (·.1)
    refuseAtModel p f.show src src.obs (src.ars.map (·.1)) reading [t.src, t.tgt, e] t
    atModel p f.show m mor.src mor.ctx e mor.obs (mor.ars.map fun (s, x) => (s, x.mapEnds Ty.toPTy)) []
      (t.mapEnds Ty.toPTy) a b
  | .atIn p binds n => checkAtIn p f.show binds n a b
  | .atM p kx g => do
    let ctx ← read
    let k ← resolveModel kx
    let (ks, kobs) ← formObsM p f.show k
    let some src := (ctx.env.withSketch ctx.sk).sketch? ks
      | fail p none (.unknownSketch ks)
    let (t, e) ← checkElsewhere src s!"the expression of {ks} at {kx.show}" p (do checkAr g (← fresh) (← fresh))
    unless e.isUnit do
      fail p f.show (.unsupported "an expression in a context at a model expression is not supported")
    unless t.owed.isEmpty do
      fail p f.show (.diagram ["a cone or cocone at a model is written in a definition of the model's source, which owes its edges there"])
    expect p f.show .source a (t.src.subst kobs).toPTy
    expect p f.show .target b (t.tgt.subst kobs).toPTy
    pure (.wk ctx.cx (.atM (k.mapM (m := Id) (pure ∘ Ty.toPTy)) ks (t.mapEnds Ty.toPTy) a b))
  | .leg p k d l => do
    let dg ← resolveDia p d
    let whole := (dg.ob k).toPTy
    let some x := dg.vertices.lookup l
      | fail p f.show (.noLabel k.memberEnd l whole)
    match k with
    | .record => do expect p f.show .source a whole; expect p f.show .target b x.toPTy
    | .variant => do expect p f.show .source a x.toPTy; expect p f.show .target b whole
    pure (.leg k dg.show l a b)
  | .mediate p k d legs => do
    let dg ← resolveDia p d
    let legs ← canonicalM p f.show legs
    if let some (l, _) := legs.find? fun (l, _) => (dg.vertices.lookup l).isNone then
      fail p f.show (.diagram [s!"{l} is not a vertex of {dg.show}"])
    match k with
    | .record => expect p f.show .target b (dg.ob k).toPTy
    | .variant => expect p f.show .source a (dg.ob k).toPTy
    let (_, missing) := dg.forest (legs.map (·.1)) (k == .variant)
    unless missing.isEmpty do
      fail p f.show (.diagram [s!"no leg is given at or found along the edges for: {", ".intercalate missing}",
        s!"the legs given, followed {if k == .record then "along" else "against"} the edges in the order written, reach every vertex"])
    let given ← legs.mapM fun (l, g) => do
      let x := ((dg.vertices.lookup l).getD .unit).toPTy
      match k with
      | .record => pure (l, ← checkAr g a x)
      | .variant => pure (l, ← checkAr g x b)
    pure (.mediate k dg.show (legs.map (·.1)) (← read).cx given a b)
  | .split p g => do
    let ctx ← read
    -- The arrow tested is an edge of the parts.
    let g ← checkClosed f.show p g none
    let .row .variant alts := g.tgt
      | fail p f.show (.wrongShape .target .variant g.tgt.toPTy)
    if g.src.hasVar then
      fail p f.show (.diagram ["the arrow tested mentions an object variable: its parts are closed diagrams"])
    let part (l : Name) (x : Ty) : Ty :=
      .dia .record "" [("o", g.tgt), ("x", g.src), ("y", x)] [("x", "o", g), ("y", "o", .inj l x g.tgt)]
    expect p f.show .source a g.src.toPTy
    expect p f.show .target b (Ty.row .variant (alts.map fun (l, x) => (l, part l x))).toPTy
    pure (.wk ctx.cx (.split (g.mapEnds Ty.toPTy) a b))
  | .lift p _ | .mapF p _ _ =>
    fail p f.show (.unsupported "lift, and map at a functor written in place, are forms of the formal kernel: a file with them declares a functor or is read with --formal")

/-- A model expression: `id` the generic model of this sketch; a declared model into this sketch,
standing for itself at the generic model; a data type free on a sketch at objects; `(seq M … K)`
the reduct of `K` along each declared model, the last first. -/
partial def resolveModel (k : MExp) : M (MForm Ty) := do
  let ctx ← read
  match k with
  | .generic _ => pure (.generic ctx.sk.name)
  | .name p n =>
    match ctx.env.morphisms.find? (·.name == n), ctx.env.fdatas.find? (·.name == n) with
    | some m, _ =>
      unless m.written.isSome do
        fail p none (.unsupported s!"the model {n} is not between sketches: a model expression is at a model of a sketch with laws that a data type is free on")
      unless m.tgt == ctx.sk.name do
        fail p none (.unsupported s!"the model {n} is into {m.tgt}: here, in {if ctx.sk.name.isEmpty then "the top level" else ctx.sk.name}, it is written (seq {n} K) at a model K of {m.tgt}")
      pure (.reduct n (.generic ctx.sk.name))
    | none, some d =>
      unless d.params.isEmpty do fail p none (.dataArity n d.params.length 0)
      pure (.free n [])
    | none, none => fail p none (.unknownMorphism n)
  | .app p n args => do
    let some d := ctx.env.fdatas.find? (·.name == n)
      | fail p none (.unsupported s!"{n} is no data type free on a sketch: no model is written ({n} A …)")
    unless d.params.length == args.length do fail p none (.dataArity n d.params.length args.length)
    pure (.free n (← args.mapM resolveOb))
  | .seq p parts =>
    match parts.reverse with
    | [] => fail p none (.unsupported "(seq) is no model")
    | last :: along => do
      along.foldlM (init := ← resolveModel last) fun k m => do
        match m with
        | .name q n =>
          let some m := ctx.env.morphisms.find? (·.name == n)
            | fail q none (.unknownMorphism n)
          unless m.written.isSome do
            fail q none (.unsupported s!"the model {n} is not between sketches: a model expression is at a model of a sketch with laws that a data type is free on")
          pure (.reduct n k)
        | m => fail p none (.unsupported s!"in (seq M … K) each M is a declared model, not {m.show}")

/-- The sketch the model expression is a model of, and its object images here. -/
partial def formObsM (p : Pos) (shown : String) (k : MForm Ty) : M (Name × List (Name × Ty)) := do
  let ctx ← read
  match (ctx.env.withSketch ctx.sk).formObs k with
  | .ok r => pure r
  | .error why => fail p shown (.unsupported why)

/-- The fold out of the free data type into the model: from the data type at the model's objects
for its parameter sorts, into the model's object for its other sort. -/
partial def checkFoldM (p : Pos) (shown : String) (fd : FData) (kx : MExp) (a b : PTy) : M (Tm PTy) := do
  let k ← resolveModel kx
  let (ks, kobs) ← formObsM p shown k
  unless ks == fd.free do
    fail p shown (.unsupported s!"{kx.show} is a model of {ks}: a fold out of {fd.name} is into a model of {fd.free}")
  let inst := fd.params.map fun x =>
    (((fd.binds.find? (·.2 == x)).map (·.1)).bind (List.lookup · kobs)).getD .unit
  expect p shown .source a (Ty.app fd.name inst).toPTy
  expect p shown .target b ((kobs.lookup fd.sort).getD .unit).toPTy
  pure (.foldM fd.name (k.mapM (m := Id) (pure ∘ Ty.toPTy)) a b)

/-- The definition `n`, of the empty context, at the model written in place: its sketch is the
source, each listed symbol goes to its image and every other symbol to itself, which this sketch
must have from the source. The images are in the current context. -/
partial def checkAtIn (p : Pos) (shown : String) (binds : List (Name × SExp)) (n : Name) (a b : PTy) :
    M (Tm PTy) := do
  let ctx ← read
  -- this sketch as checked so far: the definition may be of it
  let env := ctx.env.withSketch ctx.sk
  let (home, d) ← match ((ctx.env.defsOf ctx.sk).find? (·.2.name == n)) with
    | some hd => pure hd
    | none =>
      let named := env.sketches.flatMap fun sk =>
        (sk.defs.filter fun d => d.name == n || s!"{sk.name}.{d.name}" == n).map ((sk.name, ·))
      match named with
      | [hd] => pure hd
      | hs => fail p shown (.unknownDefinition n (hs.map (·.1)))
  let some src := env.sketch? home
    | fail p none (.unknownSketch home)
  if let some (x, _) := binds.find? fun (x, _) => !src.obs.contains x && (src.ars.lookup x).isNone then
    fail p shown (.notSymbol x home)
  unless d.ctx.isUnit do
    fail p shown (.unsupported "a model in place is at a definition of the empty context")
  -- A model in place owes nothing, so its source has no law to owe.
  unless src.laws.isEmpty do
    fail p shown (.unsupported s!"{home} has laws: a model of it is declared with model, which owes them")
  -- An unlisted symbol goes to itself: this sketch must have it from the source.
  -- (an object and an arrow of one name are apart: each by its kind)
  let mine (isAr : Bool) (x : Name) := (if isAr then (ctx.sk.ars.lookup x).isSome else ctx.sk.obs.contains x)
    && ctx.env.homeOf ctx.sk x isAr == ctx.env.homeOf src x isAr
  let unlisted := (src.obs.map ((false, ·)) ++ src.ars.map ((true, ·.1))).find? fun (isAr, x) =>
    (binds.lookup x).isNone && !mine isAr x
  if let some (_, x) := unlisted then
    fail p shown (.notInherited x home ctx.sk.name)
  let readErr {α : Type} : Except ReadError α → M α
    | .ok x => pure x
    | .error e => throw (.read e)
  let obs ← src.obs.mapM fun o => do
    match binds.lookup o with
    | some x => pure (o, ← resolveOb (← readErr (readOb x)))
    | none => pure (o, ← resolveOb (.name p o))
  let gam := ctx.cx
  let ars ← src.ars.mapM fun (s, dom, cod) => do
    let image ← match binds.lookup s with
      | some x => readErr (readAr x)
      | none => pure (.name p s)
    pure (s, ← inContext gam (checkAr image (dom.subst obs).toPTy (cod.subst obs).toPTy))
  let movedObs := (binds.map (·.1)).filter src.obs.contains
  -- An object a data type of the source defines, at the ends of the definition, is read here by
  -- its name: it must be this sketch's own from the source, and the model may not move an object
  -- symbol, over all of which the data type is made.
  -- (anywhere at the ends, edges included, read in the source; a data type is in no extension)
  let dataAtEnds := (Site.universe env Via.written (d.ends.map fun a => ⟨home, .ty a⟩)).filterMap fun s =>
    match s with
    | ⟨h, .ty (.sym o)⟩ => if h == home && (src.dataOf o).isSome then some o else none
    | _ => none
  if let some o := dataAtEnds.head? then
    unless home == ctx.sk.name do
      fail p shown (.unsupported s!"{n} is at {o}, which a data type of {home} defines: {ctx.sk.name} does not have it from {home}, and a model in place does not move a data type")
    if let some x := movedObs.head? then
      fail p shown (.unsupported s!"{n} is at {o}, which a data type of {home} defines over the object symbols of {home}: the model moves {x}, and a model in place does not move a data type")
  let moved := (binds.map (·.1)).filter fun x => (src.ars.lookup x).isSome
  let gamUnit := match ← resolve gam with
    | .row .record [] => true
    | _ => false
  let reading := if gamUnit then [] else moved.filter fun x => ((ars.lookup x).map (·.readsCx)).getD false
  refuseAtModel p shown src movedObs moved reading d.ends (.defn home d.name [] d.src d.tgt)
  -- The reference is the caller's: its signature at the caller's objects for the definition's
  -- variables and translated along the model, at once (an image may be a variable of the
  -- caller named like one of the definition's). The model is the images, apart from it.
  let σ ← d.vars.mapM fun x => do pure (x, ← fresh)
  let t := Tm.defn home d.name (σ.map (·.2)) ((d.src.instP σ).substSym obs) ((d.tgt.instP σ).substSym obs)
  expect p shown .source a t.src
  expect p shown .target b t.tgt
  pure (Tm.at "" home gam Ty.unit.toPTy (obs.map fun (o, x) => (o, x.toPTy)) ars (binds.map (·.1)) t a b)

end

/-- Check a whole expression from `a` to `b`: every end found, every name resolved. -/
def checkWhole (f : Ar) (a b : PTy) : M (Tm Ty) := do
  let t ← checkAr f a b
  settle
  finish t

/-! ## Declarations -/

def Sketch.hasObject (sk : Sketch) (n : Name) : Bool :=
  sk.obs.contains n || (sk.aliases.lookup n).isSome || (sk.dataOf n).isSome
def Sketch.hasArrow (sk : Sketch) (n : Name) : Bool :=
  (sk.ars.lookup n).isSome || sk.defs.any (·.name == n)
    || sk.datas.any fun d => d.ctors.any fun (c, _) => n == c || n == d.symbol c

def unlessDeclared (p : Pos) (declared : Bool) (kind : String) (n : Name) : M Unit :=
  if declared then fail p none (.redeclared kind n) else pure ()

/-- A name that occurs twice. -/
def repeated : List Name → Option Name
  | [] => none
  | n :: ns => if ns.contains n then some n else repeated ns

/-- Check a data type against its sketch and the sketch it is free on. -/
def checkData (sk : Sketch) (p : Pos) (n free : Name) (params : List (Name × Ob))
    (sorts : List (Name × Name)) : M Data := do
  unless sk.host.isSome do
    fail p none (.notHosted sk.name "a data type extends a hosted sketch")
  unlessDeclared p (sk.datas.any (·.name == n)) "data type" n
  let some fr := (← read).env.sketch? free
    | fail p none (.unknownSketch free)
  unless fr.laws.isEmpty do
    fail p none (.dataLaws free (fr.laws.map (·.name)))
  let params ← canonicalM p (form "free" (free :: params.map (·.1))) (← params.mapM fun (q, a) => do pure (q, ← resolveOb a))
  let defined := fr.obs.filter fun o => (params.lookup o).isNone
  let given := sorts.map (·.1)
  let extra := params.map (·.1) ++ given |>.filter (!fr.obs.contains ·)
  unless extra.isEmpty && given.length == defined.length && defined.all given.contains do
    fail p none (.dataSorts free (defined.filter (!given.contains ·)) extra)
  match repeated (sorts.map (·.2)) with
  | some o => fail p none (.redeclared "object" o)
  | none => sorts.forM fun (_, o) => unlessDeclared p (sk.hasObject o) "object" o
  let σ := params ++ sorts.map fun (s, o) => (s, .sym o)
  let ctors ← fr.ars.mapM fun (c, dom, cod) => do
    let defines := match cod with
      | .sym s => (sorts.lookup s).isSome
      | _ => false
    unless defines do
      fail p none (.dataTarget c cod free)
    -- after the parameters are put in: a diagram there would be hidden in an object symbol
    unless (dom.subst σ).diagrams.isEmpty do
      fail p none (.diagram [s!"the constructor {c} of {free} has a diagram in its domain: not in the prototype"])
    pure (c, dom.subst σ, cod.subst σ)
  pure { name := n, free, params, sorts, ctors := ← canonicalM p n ctors }

/-- The sides of a law or a theorem: of one type, found or given. -/
def checkSides (p : Pos) (ends : Option (Ob × Ob)) (sides : List Ar) : M (Ty × Ty × List (Tm Ty)) := do
  let ts ← match ends with
    | some (a, b) => do
      let (a, b) := ((← resolveOb a).toPTy, (← resolveOb b).toPTy)
      sides.mapM fun f => checkAr f a b
    | none => do
      let ts ← sides.mapM fun f => do checkAr f (← fresh) (← fresh)
      let l := ts.headD default
      ts.drop 1 |>.forM fun r => do
        unless (← unify l.src r.src) && (← unify l.tgt r.tgt) do
          fail p none (.lawEnds (← resolve l.src) (← resolve l.tgt) (← resolve r.src) (← resolve r.tgt))
      pure ts
  settle
  let ts ← ts.mapM finish
  let l := ts.headD default
  pure (l.src, l.tgt, ts)

def checkEquation (p : Pos) (n : Name) (ends : Option (Ob × Ob)) (lhs rhs : Ar) : M Law := do
  let (a, b, ts) ← checkSides p ends [lhs, rhs]
  pure { name := n, src := a, tgt := b, lhs := ts.headD default, rhs := ts.getLastD default }

/-- How many declarations of the file have a place in its order besides those of its sketches:
data types, and models between sketches, which owe their laws to the prover. -/
def Checked.placedOutside (env : Checked) : Nat :=
  env.datas.length + env.fdatas.length + (env.morphisms.filter (·.written.isSome)).length

/-- Check one item against the sketch so far, and add it. -/
def checkItem (env : Checked) (sk : Sketch) (item : Item) : Except Error Sketch :=
  let where_ := if sk.name.isEmpty then "" else s!" of sketch {sk.name}"
  let within {α : Type} (what : String) (n : Name) (x : M α) (vars : List Name := []) : Except Error α :=
    run env sk s!"{what} {n}{where_}" item.pos x vars
  -- The place of a declaration in the file: after everything declared so far, in any sketch.
  let seq := env.placedOutside + ((env.sketches.filter (·.name != sk.name)).map Sketch.placed).sum + sk.placed
  let stated (n : Name) := sk.laws.any (·.name == n) || sk.theorems.any (·.law.name == n)
  match item with
  | .data p n free params sorts => within "data type" n do
    pure { sk with datas := sk.datas ++ [{ (← checkData sk p n free params sorts) with seq }] }
  | .theorem p n mode vars ends sides => within "theorem" n (vars := vars) do
    unlessDeclared p (stated n) "law or theorem" n
    let (a, b, steps) ← checkSides p ends sides
    let law : Law := { name := n, src := a, tgt := b, lhs := steps.headD default, rhs := steps.getLastD default, seq, vars }
    pure { sk with theorems := sk.theorems ++ [{ law, mode, seq, steps }] }
  | .realises p n ends c f a b => within "realisation" n do
    unlessDeclared p (stated n) "law or theorem" n
    -- the square: the code then the output reading, the input reading then the meaning
    let (src, tgt, steps) ← checkSides p ends [.seq p [c, b], .seq p [a, f]]
    let parts := match steps with
      | [.seq c' b', .seq a' f'] => some [c', f', a', b']
      | _ => none
    let law : Law := { name := n, src, tgt, lhs := steps.headD default, rhs := steps.getLastD default, seq }
    pure { sk with theorems := sk.theorems ++ [{ law, mode := .forward, seq, steps, realises := parts }] }
  | .project p n uses t r a st => within "projection" n do
    unlessDeclared p (stated n) "law or theorem" n
    for u in uses do
      unless sk.theorems.any (fun th => th.law.name == u && th.realises.isSome) do
        fail p none (.unsupported s!"{u} is no realisation of {if sk.name.isEmpty then "the top level" else sk.name} declared before")
    let (t, r) := (← resolveOb t, ← resolveOb r)
    -- what it owes: storing, then reading back, is the identity
    let store ← checkWhole st t.toPTy r.toPTy
    let read ← checkWhole a r.toPTy t.toPTy
    let law : Law := { name := n, src := t, tgt := t, lhs := .seq store read, rhs := .id t, seq }
    pure { sk with theorems := sk.theorems ++ [{ law, mode := .norule, seq, steps := [law.lhs, law.rhs], projects := some (uses, t, r, read, store) }] }
  | .admit p n => within "admission of" n do
    if sk.theorems.any (·.law.name == n) then
      pure { sk with theorems := sk.theorems.map fun t => if t.law.name == n then { t with admitted := true } else t }
    else if sk.defs.any (·.name == n) then
      pure { sk with defs := sk.defs.map fun d => if d.name == n then { d with admitted := true } else d }
    else fail p none (.unknownTheorem n)
  | .dia p n vs es => within "diagram" n do
    unlessDeclared p (sk.diagrams.any (·.name == n)) "diagram" n
    pure { sk with diagrams := sk.diagrams ++ [← checkDia p n vs es] }
  | .ob p n => within "object symbol" n do
    unlessDeclared p (sk.hasObject n) "object" n
    pure { sk with obs := sk.obs ++ [n] }
  | .alias p n a => within "alias" n do
    unlessDeclared p (sk.hasObject n) "object" n
    pure { sk with aliases := sk.aliases ++ [(n, ← resolveOb a)] }
  | .ar p n a b => within "arrow symbol" n do
    unlessDeclared p (sk.hasArrow n) "arrow" n
    pure { sk with ars := sk.ars ++ [(n, ← resolveOb a, ← resolveOb b)] }
  | .defn p n vars c a b f => within "definition" n (vars := vars) do
    unlessDeclared p (sk.hasArrow n) "arrow" n
    let a ← resolveOb a
    let b ← resolveOb b
    let c ← match c with
      | some c => resolveOb c
      | none => pure .unit
    let body ← inContext c.toPTy (checkWhole f a.toPTy b.toPTy)
    pure { sk with defs := sk.defs ++ [{ name := n, src := a, tgt := b, body, seq, vars, ctx := c }] }
  | .law p n ends lhs rhs => within "law" n do
    unlessDeclared p (stated n) "law or theorem" n
    let l ← checkEquation p n ends lhs rhs
    unless (l.lhs.owed ++ l.rhs.owed).isEmpty do
      fail p none (.diagram ["a law is assumed, not proved: a cone or cocone that owes its edges is written in a definition"])
    pure { sk with laws := sk.laws ++ [{ l with seq }] }

/-- Each of the symbols `wanted` of the sketch is bound exactly once, and nothing else is. -/
def checkBindings (decl : String) (p : Pos) (kind : String) (sketch : Name) (wanted given : List Name) :
    Except Error Unit := do
  if let some n := repeated given then
    throw (.check ⟨p, decl, none, .redeclared s!"binding of the {kind}" n⟩)
  let missing := wanted.filter (!given.contains ·)
  let extra := given.filter (!wanted.contains ·)
  unless missing.isEmpty && extra.isEmpty do
    throw (.check ⟨p, decl, none, .bindings kind sketch missing extra⟩)

/-- The host of a sketch: each object symbol at a host type, each arrow symbol at a host entry
whose type is the symbol's with the host types in place of the object symbols. A law of a
hosted sketch is a claim about the host: an obligation, like a law at a model. -/
def checkHost (env : Checked) (p : Pos) (n : Name) (obs ars : List (Binding Name)) : Except Error Checked := do
  let decl := s!"host of {n}"
  let err {α : Type} (q : Pos) (problem : Problem) : Except Error α := throw (.check ⟨q, decl, none, problem⟩)
  let some sk := env.sketch? n
    | err p (.unknownSketch n)
  if sk.host.isSome then err p (.redeclared "host of" n)
  checkBindings decl p "object" n sk.obs (obs.map (·.symbol))
  checkBindings decl p "arrow" n (sk.ars.map (·.1)) (ars.map (·.symbol))
  obs.forM fun b => unless hostTypes.contains b.image do err b.pos (.unknownHost "type" b.image hostTypes)
  let σ := obs.map fun b => (b.symbol, Ty.sym b.image)
  ars.forM fun b => do
    let some entry := hostEntry? b.image
      | err b.pos (.unknownHost "entry" b.image ("a numeral" :: hostTable.map (·.name)))
    let (dom, cod) := (sk.ars.lookup b.symbol).getD (.unit, .unit)
    unless (dom.subst σ).beq entry.dom && (cod.subst σ).beq entry.cod do
      err b.pos (.hostType b.symbol (dom.subst σ) (cod.subst σ) entry.name entry.dom entry.cod)
  let host : Host := ⟨obs.map fun b => (b.symbol, b.image), ars.map fun b => (b.symbol, b.image)⟩
  let owed := sk.laws.map fun l => { model := none, law := l.name, of := n, host := n, src := l.src, tgt := l.tgt, lhs := l.lhs, rhs := l.rhs : Obligation }
  pure { env.withSketch { sk with host := some host } with obligations := env.obligations ++ owed }

/-- A morphism into a hosted sketch: an object expression of the target for each object symbol
of the source, an arrow expression for each arrow symbol, checked between the images of the
symbol's ends. Each law of the source is owed. -/
def checkMorphism (env : Checked) (p : Pos) (n : Name) (c : Option Ob) (s t : Name) (obs : List (Binding Ob))
    (ars : List (Binding Ar)) : Except Error Checked := do
  let (obsWritten, arsWritten) := (obs.map (·.symbol), ars.map (·.symbol))
  let decl := s!"model {n}"
  let err {α : Type} (problem : Problem) : Except Error α := throw (.check ⟨p, decl, none, problem⟩)
  if env.morphisms.any (·.name == n) then err (.redeclared "model" n)
  let some src := env.sketch? s
    | err (.unknownSketch s)
  let some tgt := env.sketch? t
    | err (.unknownSketch t)
  unless src.host.isNone && src.datas.isEmpty do err (.notPlain s)
  -- Between sketches: a model of a sketch with laws that a data type is free on, into a sketch with
  -- no host. What it owes, its source's laws over the generic model of its target, is the prover's.
  let between := !src.laws.isEmpty && tgt.host.isNone && env.fdatas.any (·.free == s)
    -- in a file of the formal kernel, a model between sketches of a free functor's sketch
    || tgt.host.isNone && env.freeOn.contains s
  unless between || tgt.host.isSome || src.laws.isEmpty do
    err (.notHosted t "the target of a model of a sketch with laws is a hosted sketch: its laws are tested there")
  -- Between sketches a symbol not listed goes to the symbol of its name, which the target has from
  -- the source.
  let (obs, ars) ← if !between then do
      checkBindings decl p "object" s src.obs (obs.map (·.symbol))
      checkBindings decl p "arrow" s (src.ars.map (·.1)) (ars.map (·.symbol))
      pure (obs, ars)
    else do
      if c.isSome then err (.unsupported "a model between sketches has its images in the empty context")
      if let some x := repeated (obs.map (·.symbol) ++ ars.map (·.symbol)) then err (.redeclared "binding of the symbol" x)
      let extra := (obs.map (·.symbol)).filter (!src.obs.contains ·) ++ (ars.map (·.symbol)).filter fun x => (src.ars.lookup x).isNone
      unless extra.isEmpty do err (.bindings "symbol" s [] extra)
      let kept (isAr : Bool) (x : Name) : Except Error Unit :=
        if (if isAr then (tgt.ars.lookup x).isSome else tgt.obs.contains x) && env.homeOf tgt x isAr == env.homeOf src x isAr then pure ()
        else err (.notInherited x s t)
      let obs ← src.obs.mapM fun o => match obs.find? (·.symbol == o) with
        | some b => pure b
        | none => do kept false o; pure ⟨p, o, Ob.name p o⟩
      let ars ← src.ars.mapM fun (x, _) => match ars.find? (·.symbol == x) with
        | some b => pure b
        | none => do kept true x; pure ⟨p, x, Ar.name p x⟩
      pure (obs, ars)
  let image (x : Name) := s!"the image of {x} in model {n}"
  let gam ← match c with
    | some c => run env tgt s!"the context of model {n}" p (resolveOb c)
    | none => pure .unit
  let obImages ← obs.mapM fun b => do pure (b.symbol, ← run env tgt (image b.symbol) b.pos (resolveOb b.image))
  let arImages ← ars.mapM fun b => do
    let (dom, cod) := (src.ars.lookup b.symbol).getD (.unit, .unit)
    if !(dom.diagrams ++ cod.diagrams).isEmpty then
      throw (.check ⟨b.pos, decl, none, .diagram [s!"the type of {b.symbol} holds a diagram: a model of it is not in the prototype"]⟩)
    let f ← run env tgt (image b.symbol) b.pos
      (inContext gam.toPTy (checkWhole b.image (dom.subst obImages).toPTy (cod.subst obImages).toPTy))
    unless f.owed.isEmpty do
      throw (.check ⟨b.pos, decl, none, .diagram ["a cone or cocone in the image of a model is written in a definition, which owes its edges"]⟩)
    pure (b.symbol, f)
  let m : Morphism := { name := n, src := s, tgt := t, ctx := gam, obs := obImages, ars := arImages,
                        written := if between then some (obsWritten ++ arsWritten) else none,
                        seq := if between then env.placedOutside + (env.sketches.map Sketch.placed).sum else 0 }
  -- A law at the model, as a base arrow: from the pair of the context and the law's source when
  -- the images are in a context.
  let side (l : Law) (f : Tm Ty) : Tm Ty :=
    let (a, b) := (l.src.subst m.obs, l.tgt.subst m.obs)
    let at_ := Tm.at n s gam .unit m.obs m.ars [] f a b
    if gam.isUnit then at_ else .run (Ty.pair gam a) b at_
  let owed := src.laws.map fun l =>
    { model := some n, law := l.name, of := s, host := t,
      src := if gam.isUnit then l.src.subst m.obs else Ty.pair gam (l.src.subst m.obs), tgt := l.tgt.subst m.obs,
      lhs := side l l.lhs, rhs := side l l.rhs : Obligation }
  pure { env with morphisms := env.morphisms ++ [m], obligations := env.obligations ++ owed }

/-- An extension of a sketch of symbols by further symbols and aliases. -/
def checkExtend (env : Checked) (p : Pos) (n base : Name) (items : List Item) : Except Error Checked := do
  let decl := s!"extension {n}"
  let err {α : Type} (q : Pos) (problem : Problem) : Except Error α := throw (.check ⟨q, decl, none, problem⟩)
  if (env.sketch? n).isSome then err p (.redeclared "sketch" n)
  let some b := env.sketch? base
    | err p (.unknownSketch base)
  unless b.host.isNone && b.datas.isEmpty do err p (.extendNotPlain base)
  -- A sketch with laws is extended by symbols and by laws, and has the laws of what it extends.
  items.forM fun
    | .ob .. | .ar .. | .alias .. | .dia .. => pure ()
    | item@(.law ..) => if b.laws.isEmpty then err item.pos .notExtend else pure ()
    | item => err item.pos .notExtend
  let start : Sketch := { name := n, parent := some base, inherited := (b.obs.length, b.aliases.length, b.ars.length),
                          obs := b.obs, aliases := b.aliases, ars := b.ars, laws := b.laws, inheritedLaws := b.laws.length }
  pure { env with sketches := env.sketches ++ [← items.foldlM (checkItem env) start] }

/-- Whether an object in which `p` holds occurs under an exponential, short of diagrams' vertices,
which are refused on their own. -/
def underExp (p : Ty → Bool) (a : Ty) : Bool :=
  a.holdsAlong (· == .ob) fun | e@(.exp ..) => e.holds p | _ => false

/-- Each occurrence of the data type in the expression, short of diagrams' vertices, is at its
parameters as listed. -/
def recursesAtParams (d : PData) (a : Ty) : Bool :=
  !a.holdsAlong (· == .ob) fun | .app t args => t == d.name && !(Ty.app t args).beq d.self | _ => false

/-- Whether a side of a law is a term of the sketch's operations: symbols, identities, composites,
projections and tuplings, the unit's among them. -/
def Tm.algebraic (t : Tm Ty) : Bool := (Site.uses [⟨"", .tm t⟩]).all fun
  | .id _ | .seq .. | .sym .. | .proj .. | .cone .. | .wk .. => true
  | _ => false

/-- A data type free on a sketch with laws, at its object variables: each sort no arrow symbol goes
into is a parameter, bound to a variable; the one other sort is the data type. Every arrow symbol
goes from a record of sorts (or one sort) to a sort, and every law is between terms of the symbols
from a record of sorts into the defined sort: a law that concluded at a parameter could equate
its elements, and a model of the laws would then not be free on them. -/
def checkDataFree (env : Checked) (p : Pos) (n : Name) (params : List Name) (free : Name) (binds : List (Name × Ob)) :
    Except Error Checked := do
  let decl := s!"data type {n}"
  let err {α : Type} (problem : Problem) : Except Error α := throw (.check ⟨p, decl, none, problem⟩)
  let no {α : Type} (why : String) : Except Error α := err (.unsupported why)
  if env.datas.any (·.name == n) || env.fdatas.any (·.name == n) then err (.redeclared "data type" n)
  if let some x := repeated params then err (.redeclared "object variable" x)
  let some fr := env.sketch? free
    | err (.unknownSketch free)
  unless fr.host.isNone && fr.datas.isEmpty && fr.diagrams.isEmpty do err (.notPlain free)
  let isSort (a : Ty) : Bool := match a with
    | .sym o => fr.obs.contains o
    | _ => false
  let sortsOf (a : Ty) : Option (List Name) := match a with
    | .sym o => if fr.obs.contains o then some [o] else none
    | .row .record r => r.mapM fun (_, b) => match b with
      | .sym o => if fr.obs.contains o then some o else none
      | _ => none
    | _ => none
  for (x, a, b) in fr.ars do
    unless (sortsOf a).isSome && isSort b do
      no s!"the arrow symbol {x} of {free} goes from {a.show} to {b.show}: a data type is free on a sketch whose arrow symbols go from records of sorts to a sort"
  let into (o : Name) := fr.ars.any fun (_, _, b) => b.beq (.sym o)
  let paramSorts := fr.obs.filter (!into ·)
  let defined := fr.obs.filter into
  let [sort] := defined
    | no s!"{free} has the sorts {", ".intercalate defined} with arrows into them: a data type free on a sketch defines one sort"
  let given := binds.map (·.1)
  unless given.length == paramSorts.length && paramSorts.all given.contains do
    err (.dataSorts free (paramSorts.filter (!given.contains ·)) (given.filter (!paramSorts.contains ·)))
  let bound ← binds.mapM fun (q, a) => match a with
    | .name _ x => if params.contains x then pure (q, x) else no s!"the parameter sort {q} is given {x}, which is not an object variable of {n}"
    | a => no s!"the parameter sort {q} is given {a.show}: each parameter sort is given an object variable of {n}"
  if let some x := repeated (bound.map (·.2)) then no s!"the object variable {x} is given to two parameter sorts"
  if let some x := params.find? fun x => !bound.any (·.2 == x) then no s!"the object variable {x} is given to no parameter sort"
  for l in fr.laws do
    unless (sortsOf l.src).isSome && l.tgt.beq (.sym sort) && l.lhs.algebraic && l.rhs.algebraic do
      no s!"the law {l.name} of {free} is from {l.src.show} to {l.tgt.show}: each law of a sketch a data type is free on is between terms of its symbols from a record of sorts into the sort {sort}, never into a parameter"
  let self := Ty.app n (params.map .var)
  let σ := bound.map (fun (q, x) => (q, Ty.var x)) ++ [(sort, self)]
  let seq := env.placedOutside + (env.sketches.map Sketch.placed).sum
  let d : FData := { name := n, params, free, binds := bound, sort, seq,
                     ctors := fr.ars.map fun (x, a, b) => (x, a.subst σ, b.subst σ) }
  pure { env with fdatas := env.fdatas ++ [d] }

def checkDecl (env : Checked) : Decl → Except Error Checked
  | .sketch p n items => do
    if (env.sketch? n).isSome then
      throw (.check ⟨p, s!"sketch {n}", none, .redeclared "sketch" n⟩)
    pure { env with sketches := env.sketches ++ [← items.foldlM (checkItem env) { name := n }] }
  | .data p n params body => do
    let decl := s!"data type {n}"
    let err {α : Type} (problem : Problem) : Except Error α := throw (.check ⟨p, decl, none, problem⟩)
    if env.datas.any (·.name == n) || env.fdatas.any (·.name == n) then err (.redeclared "data type" n)
    if let some x := repeated params then err (.redeclared "object variable" x)
    let seq := env.placedOutside + (env.sketches.map Sketch.placed).sum
    -- The data type is visible in its own body, at its parameters.
    let self : PData := { name := n, params, ctors := [], seq }
    let body ← run { env with datas := env.datas ++ [self] } ((env.sketch? "").getD { name := "" }) decl p (resolveOb body) params
    let .row .variant ctors := body
      | err (.dataBody n)
    if ctors.any fun (_, a) => underExp (·.mentions n) a then err (.underExp n)
    unless ctors.all fun (_, a) => recursesAtParams self a do err (.dataRecursion n)
    -- A vertex of a diagram is no place for the data type: its limit or colimit is not a functor
    -- of it the recipe knows, and a vertex may hide it under an exponential.
    if ctors.any fun (_, a) => a.diagrams.any fun d => d.vertices.any fun (_, b) => b.mentions n then
      err (.diagram [s!"the data type {n} occurs in a vertex of a diagram in its own body: not in the prototype"])
    -- Nor in an edge of one: there it is a data type with no constructor yet, whose fold is anything.
    if ctors.any fun (_, a) => (Site.uses [⟨"", .ty a⟩]).any fun u =>
        (match u with | .fold t .. | .map t .. | .con t .. => t == n | _ => false) || u.src.mentions n || u.tgt.mentions n then
      err (.diagram [s!"the data type {n} occurs in an edge of a diagram in its own body: not in the prototype"])
    -- A data type is no declaration that is admitted: its body names no definition, which may not be.
    if ctors.any fun (_, a) => !(Site.defRefs [⟨"", .ty a⟩]).isEmpty then
      err (.diagram [s!"an edge in the body of the data type {n} names a definition: a data type's diagrams are of constructors and primitives"])
    -- Functions stored in data are not in the prototype: no parameter under an exponential.
    if ctors.any fun (_, a) => params.any fun x => underExp (fun | .var y => y == x | _ => false) a then err (.paramUnderExp n)
    pure { env with datas := env.datas ++ [{ self with ctors }] }
  | .over p n items => do
    -- Items at the top level are over the sketch with the empty name, made when first needed.
    let env := if n.isEmpty && (env.sketch? n).isNone then { env with sketches := env.sketches ++ [{ name := n }] } else env
    let some sk := env.sketch? n
      | throw (.check ⟨p, s!"over {n}", none, .unknownSketch n⟩)
    items.forM fun
      | .alias .. | .defn .. | .data .. | .theorem .. | .admit .. | .dia .. | .realises .. | .project .. => pure ()
      | item => throw (.check ⟨item.pos, s!"over {n}", none, .notOver⟩)
    pure (env.withSketch (← items.foldlM (checkItem env) sk))
  | .extend p n base items => checkExtend env p n base items
  | .dataFree p n params free binds => checkDataFree env p n params free binds
  | .host p n obs ars => checkHost env p n obs ars
  | .model p n c s t obs ars => checkMorphism env p n c s t obs ars
  | .eval p n f => do
    let decl := s!"eval over {n}"
    let some sk := env.sketch? n
      | throw (.check ⟨p, decl, none, .unknownSketch n⟩)
    unless sk.host.isSome do
      throw (.check ⟨p, decl, none, .notHosted n "only an arrow of a hosted sketch has a value"⟩)
    let f ← run env sk decl p do checkWhole f Ty.unit.toPTy (← fresh)
    unless f.owed.isEmpty do
      throw (.check ⟨p, decl, none, .diagram ["a cone or cocone that owes its edges is written in a definition, which is admitted first"]⟩)
    pure { env with runs := env.runs ++ [.value n f] }
  | .functor p n _ _ _ =>
    throw (.check ⟨p, s!"functor {n}", none, .unsupported "a functor is a declaration of the formal kernel: lawvere reads a file with one by the formal checker"⟩)
  | .test p m law f => do
    let decl := s!"test of {law} at {m}"
    let some o := env.obligations.find? fun o => o.law == law && o.model.getD o.host == m
      | throw (.check ⟨p, decl, none, .unknownLaw m law⟩)
    let some sk := env.sketch? o.host
      | throw (.check ⟨p, decl, none, .unknownSketch o.host⟩)
    let f ← run env sk decl p (checkWhole f Ty.unit.toPTy o.src.toPTy)
    unless f.owed.isEmpty do
      throw (.check ⟨p, decl, none, .diagram ["a cone or cocone that owes its edges is written in a definition, which is admitted first"]⟩)
    pure { env with runs := env.runs ++ [.test o f] }

/-- Check the declarations of a file, in order. -/
def check (decls : List Decl) : Except Error Checked := decls.foldlM checkDecl {}

/-- Source text to its checked declarations and undecided obligations, or the first error. -/
def checkSource (src : String) : Except Error Checked :=
  match readDecls src with
  | .ok decls => check decls
  | .error e => .error (.read e)

/-- A definition other than the one at `self` that the sites reach, through what they name in
turn, whose own cones or cocones owe something and that no `(admit …)` accepts: what uses it is not
admitted until it is. -/
def Checked.owingUse (c : Checked) (roots : List Site) (self : Option (Name × Name) := none) : Option (Name × Name) :=
  (Site.universe c (fun _ => true) roots).findSome? fun
    | ⟨h, .defn d⟩ => if some (h, d.name) != self && !d.admitted && !d.body.owed.isEmpty then some (h, d.name) else none
    | _ => none

/-- The ends of the sketch's arrow symbols: every term of the sketch's theory may hold its symbols,
which the definitions of the sketch take, and with them their types. -/
def Sketch.symbolSites (sk : Sketch) : List Site := sk.ars.flatMap fun (_, a, b) => [⟨sk.name, .ty a⟩, ⟨sk.name, .ty b⟩]

/-- A declaration by its sketch and name, as a verdict names it. -/
def declName (sk n : Name) : String := if sk.isEmpty then n else s!"{sk}.{n}"

/-- What checking does not decide of definitions and theorems: each equation that the cones and
cocones of one owe, and each that uses a definition owing something. None of them is admitted, nor
its mediating arrows well formed, until `lawvere prove` proves what is owed. -/
def Checked.owingLines (c : Checked) : List String :=
  let owes (who : String) (os : List Owed) (admitted : Bool := false) : List String := (os.map fun o =>
    s!"; not decided: {who} owes {o.what}: {form "=" [o.law.lhs.show, o.law.rhs.show]} : {showEnds o.law.src.show o.law.tgt.show}; "
      ++ if admitted then "admitted without proof" else "not admitted until lawvere prove proves it").eraseDups
  let uses (who : String) (roots : List Site) (self : Option (Name × Name)) : List String :=
    match c.owingUse roots self with
    | some (h, e) => [s!"; not decided: {who} uses {declName h e}, which owes equations; not admitted until lawvere prove admits that"]
    | none => []
  c.sketches.flatMap fun sk =>
    let site (t : Tm Ty) : Site := ⟨sk.name, .tm t⟩
    sk.defs.flatMap (fun d =>
      let who := declName sk.name d.name
      owes who d.body.owed d.admitted ++ uses who (⟨sk.name, .defn d⟩ :: sk.symbolSites) (some (sk.name, d.name)))
    ++ (sk.theorems.flatMap fun t =>
      let who := declName sk.name t.law.name
      owes who (t.steps.flatMap Tm.owed) t.admitted ++ uses who (t.steps.map site ++ sk.symbolSites) none)
    -- a law at a model, tested on samples, through such a definition: its test says nothing
    ++ c.obligations.flatMap fun o =>
      if o.host != sk.name then [] else uses o.subject [⟨o.host, .tm o.lhs⟩, ⟨o.host, .tm o.rhs⟩] none

/-- What `lawvere check` prints: the checked declarations in canonical source form, then what is not
decided. -/
def Checked.report (c : Checked) : String := "\n".intercalate (c.show :: c.owingLines)

/-- What the tool prints for a source text. -/
def report (src : String) : String :=
  match checkSource src with
  | .ok c => c.report
  | .error e => e.show

end Lawvere.Lang
