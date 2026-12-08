import LawvereNext.Lang.Syntax

/-!
# The checked form

What the checker returns: object expressions in canonical form (aliases expanded, rows in
code-point order of their names, no name twice), arrow expressions with both ends of every
sub-expression, and sketches as the lists of what they declare. This is the input of the
evaluator.
-/

namespace Lawvere.Lang

/-- A model expression as checked: the generic model of the sketch `sk`, read where it is written
(inside `over sk`, or in a rule at every model); the free model of the data type `d` at objects; the
reduct of `k` along the declared model `m`. Its images are found from it, never stored. -/
inductive MForm (τ : Type) where
  | generic (sk : Name)
  | free (d : Name) (inst : List τ)
  | reduct (m : Name) (k : MForm τ)
deriving Inhabited

def MForm.mapM {m : Type → Type} [Monad m] {σ τ : Type} (h : σ → m τ) : MForm σ → m (MForm τ)
  | .generic sk => pure (.generic sk)
  | .free d inst => .free d <$> inst.mapM h
  | .reduct n k => .reduct n <$> k.mapM h

/-- The declared models the expression is a reduct along, outermost first. -/
def MForm.models {τ : Type} : MForm τ → List Name
  | .generic _ => []
  | .free .. => []
  | .reduct n k => n :: k.models

/-- In source form: a reduct of the generic model along `m` is written `m`, as inside `over`. -/
def MForm.showWith {τ : Type} (ob : τ → String) : MForm τ → String
  | .reduct n (.generic _) => n
  | k@(.reduct ..) => form "seq" (k.models ++ [last k])
  | k => last k
where
  last : MForm τ → String
    | .generic _ => "id"
    | .free d [] => d
    | .free d inst => form d (inst.map ob)
    | .reduct _ k => last k

/-- Checked arrow expressions over annotations `τ`: at each node its source `a` and target `b`
(for a composite, those of its parts). The legs of a cone and of a case are in the order of the
row they build or consume, and those of a fold in the order of the constructors' names. A name
is resolved to an arrow symbol or to a definition of its home sketch; a constructor of the data
type `D` is the symbol `D.c`. A fold names the object it goes out of, or the data type.

Every node is read in the context of the expression it is part of; `run` and `sub` change it for
their part, and `at` for its expression over the source of the model. -/
inductive Tm (τ : Type) where
  | id (a : τ)
  | seq (f g : Tm τ)
  | sym (s : Name) (a b : τ)
  /-- A definition of the sketch `home` (this one, one it extends, or the top level, the empty
  name), at objects for its object variables. -/
  | defn (home d : Name) (inst : List τ) (a b : τ)
  /-- The constructor `c` of the data type `t`, at the instance its target shows. -/
  | con (t c : Name) (a b : τ)
  | proj (l : Name) (a b : τ)
  | cone (a b : τ) (legs : List (Name × Tm τ))
  | inj (l : Name) (a b : τ)
  | case (a b : τ) (legs : List (Name × Tm τ))
  | lit (n : Nat) (a b : τ)
  | fold (d : Name) (a b : τ) (legs : List (Name × Tm τ))
  /-- The action of the data type `t` on one arrow for each of its parameters. -/
  | map (t : Name) (a b : τ) (fs : List (Tm τ))
  /-- `f`, an expression of the sketch `src` in the context `fctx`, at the model `m` (the empty
  name for a model written in place, whose bindings `written` are printed): an object for each
  object symbol of `src` and an arrow for each arrow symbol, in the order `src` declares them, the
  arrows in the context `gam`. At a model in place `f` is a reference to a definition of `src`
  made here: its instance and its ends (the signature translated along the model) are objects of
  the expression around, and only the definition's symbols are read through the model. -/
  | at (m src : Name) (gam fctx : τ) (obs : List (Name × τ)) (ars : List (Name × Tm τ)) (written : List Name)
      (f : Tm τ) (a b : τ)
  /-- The generic point of the context `b`. -/
  | ask (a b : τ)
  /-- The transpose: the base arrow from `a`, the pair of the context of `f` and its source. -/
  | run (a b : τ) (f : Tm τ)
  /-- `f`, of the context the target of `u`, reindexed along the base arrow `u`. -/
  | sub (u f : Tm τ)
  /-- `f`, a name of the empty context, used in the context `c`. -/
  | wk (c : τ) (f : Tm τ)
  /-- The transpose into an exponential: `f` goes from the pair of `a` and the argument. -/
  | curry (a b : τ) (f : Tm τ)
  /-- Evaluation, from the pair of an exponential and its argument. -/
  | ev (a b : τ)
  /-- `(leg D l)` (`record`, from the limit) or `(coleg D l)` (`variant`, into the colimit); `shown` is
  the diagram as written. -/
  | leg (k : Former) (shown : String) (l : Name) (a b : τ)
  /-- The mediating arrow of a cone (`record`) or a cocone (`variant`) over the diagram written
  `shown`, in the context `cx`: the legs at every vertex in canonical order, those at `given` as
  written and the others found along the edges (while it is checked, only those given). -/
  | mediate (k : Former) (shown : String) (given : List Name) (cx : τ) (legs : List (Name × Tm τ)) (a b : τ)
  /-- `(split f)`, from the source of `f` to the variant of its parts. -/
  | split (f : Tm τ) (a b : τ)
  /-- The fold out of the data type `d`, free on a sketch with laws, into the model `k` of that
  sketch. -/
  | foldM (d : Name) (k : MForm τ) (a b : τ)
  /-- `f`, an expression of the sketch `src` on its own, at the model `k` of `src`. -/
  | atM (k : MForm τ) (src : Name) (f : Tm τ) (a b : τ)


instance {τ : Type} [Inhabited τ] : Inhabited (Tm τ) := ⟨.id default⟩

def Tm.src {τ : Type} : Tm τ → τ
  | .id a | .sym _ a _ | .defn _ _ _ a _ | .con _ _ a _ | .proj _ a _ | .cone a _ _ | .inj _ a _ | .case a _ _
  | .lit _ a _ | .fold _ a _ _ | .map _ a _ _ | .at _ _ _ _ _ _ _ _ a _ | .ask a _ | .run a _ _ | .curry a _ _
  | .ev a _ | .leg _ _ _ a _ | .mediate _ _ _ _ _ a _ | .split _ a _ | .foldM _ _ a _ | .atM _ _ _ a _ => a
  | .seq f _ | .sub _ f | .wk _ f => f.src

def Tm.tgt {τ : Type} : Tm τ → τ
  | .id b | .sym _ _ b | .defn _ _ _ _ b | .con _ _ _ b | .proj _ _ b | .cone _ b _ | .inj _ _ b | .case _ b _
  | .lit _ _ b | .fold _ _ b _ | .map _ _ b _ | .at _ _ _ _ _ _ _ _ _ b | .ask _ b | .run _ b _ | .curry _ b _
  | .ev _ b | .leg _ _ _ _ b | .mediate _ _ _ _ _ _ b | .split _ _ b | .foldM _ _ _ b | .atM _ _ _ _ b => b
  | .seq _ g => g.tgt
  | .sub _ f | .wk _ f => f.tgt

/-- The expression with each end replaced by its image, in a monad; the context and the
expression of `at` a model declared before, objects of the model's source, by `inner`. At a
model in place the expression is a reference made here, and is mapped by `h` too. -/
partial def Tm.mapEndsM {m : Type → Type} [Monad m] {σ τ : Type} [Inhabited τ] (h : σ → m τ) (inner : σ → m τ := h) :
    Tm σ → m (Tm τ)
  | .id a => .id <$> h a
  | .seq f g => .seq <$> f.mapEndsM h inner <*> g.mapEndsM h inner
  | .sym s a b => .sym s <$> h a <*> h b
  | .defn k d xs a b => .defn k d <$> xs.mapM h <*> h a <*> h b
  | .con t c a b => .con t c <$> h a <*> h b
  | .proj l a b => .proj l <$> h a <*> h b
  | .cone a b legs => .cone <$> h a <*> h b <*> each legs
  | .inj l a b => .inj l <$> h a <*> h b
  | .case a b legs => .case <$> h a <*> h b <*> each legs
  | .lit n a b => .lit n <$> h a <*> h b
  | .fold d a b legs => .fold d <$> h a <*> h b <*> each legs
  | .map t a b fs => .map t <$> h a <*> h b <*> fs.mapM (Tm.mapEndsM h inner)
  | .at m src g e obs ars w f a b =>
    let (i, j) := if m.isEmpty then (h, inner) else (inner, inner)
    .at m src <$> h g <*> i e <*> obs.mapM (fun (o, x) => (o, ·) <$> h x) <*> each ars <*> pure w
      <*> f.mapEndsM i j <*> h a <*> h b
  | .ask a b => .ask <$> h a <*> h b
  | .run a b f => .run <$> h a <*> h b <*> f.mapEndsM h inner
  | .sub u f => .sub <$> u.mapEndsM h inner <*> f.mapEndsM h inner
  | .wk c f => .wk <$> h c <*> f.mapEndsM h inner
  | .curry a b f => .curry <$> h a <*> h b <*> f.mapEndsM h inner
  | .ev a b => .ev <$> h a <*> h b
  | .leg k d l a b => .leg k d l <$> h a <*> h b
  | .mediate k d gs c legs a b => .mediate k d gs <$> h c <*> each legs <*> h a <*> h b
  | .split f a b => .split <$> f.mapEndsM h inner <*> h a <*> h b
  | .foldM d k a b => .foldM d <$> k.mapM h <*> h a <*> h b
  | .atM k src f a b => .atM <$> k.mapM h <*> pure src <*> f.mapEndsM inner inner <*> h a <*> h b
where
  each (legs : List (Name × Tm σ)) : m (List (Name × Tm τ)) := legs.mapM fun (l, f) => (l, ·) <$> f.mapEndsM h inner

/-- The expression with each end replaced by its image; those of the model's source in `at` by
`inner`. -/
def Tm.mapEnds {σ τ : Type} [Inhabited τ] (h : σ → τ) (f : Tm σ) (inner : σ → τ := h) : Tm τ :=
  Id.run (f.mapEndsM (m := Id) (pure ∘ h) (pure ∘ inner))

/-- Canonical object expressions. Two are the same object exactly when they are equal as data.
`var` is an object variable of the declaration it occurs in; `app` a data type at objects. -/
inductive Ty where
  | sym (o : Name)
  | var (x : Name)
  | app (t : Name) (args : List Ty)
  | row (k : Former) (row : List (Name × Ty))
  /-- The exponential: arrows from the first to the second. -/
  | exp (a b : Ty)
  /-- The limit (`record`) or colimit (`variant`) of a diagram with edges, written `name` (empty when
  written in place): its vertices in canonical order, its edges in the order written, each an arrow
  of the empty context from its source's object to its target's. -/
  | dia (k : Former) (name : Name) (vertices : List (Name × Ty)) (edges : List (Name × Name × Tm Ty))
deriving Inhabited

/-- Object expressions while their ends are being found: some parts not yet known. Only the
checker and its messages use them. -/
inductive PTy where
  | unknown (i : Nat)
  | sym (o : Name)
  | var (x : Name)
  | app (t : Name) (args : List PTy)
  | row (k : Former) (row : List (Name × PTy))
  | exp (a b : PTy)
  /-- A limit or colimit of a diagram, which is always fully known. -/
  | dia (k : Former) (name : Name) (vertices : List (Name × Ty)) (edges : List (Name × Name × Tm Ty))
deriving Inhabited

partial def Ty.toPTy : Ty → PTy
  | .sym o => .sym o
  | .var x => .var x
  | .app t args => .app t (args.map Ty.toPTy)
  | .row k r => .row k (r.map fun (l, a) => (l, a.toPTy))
  | .exp a b => .exp a.toPTy b.toPTy
  | .dia k n vs es => .dia k n vs es

/-- The object expression, if no part of it is unknown. -/
partial def PTy.toTy? : PTy → Option Ty
  | .unknown _ => none
  | .sym o => some (.sym o)
  | .var x => some (.var x)
  | .app t args => .app t <$> args.mapM PTy.toTy?
  | .row k r => .row k <$> r.mapM fun (l, a) => (l, ·) <$> a.toTy?
  | .exp a b => .exp <$> a.toTy? <*> b.toTy?
  | .dia k n vs es => some (.dia k n vs es)

/-- The entries, of a record or of a variant as asked. -/
def PTy.rowOf (k : Former) : PTy → Option (List (Name × PTy))
  | .row k' r => if k == k' then some r else none
  | _ => none

/-- The vertices of a record or a limit, or of a variant or a colimit, as asked: what a projection
or an injection is at. -/
def PTy.membersOf (k : Former) : PTy → Option (List (Name × PTy))
  | .row k' r => if k == k' then some r else none
  | .dia k' _ vs _ => if k == k' then some (vs.map fun (l, a) => (l, a.toPTy)) else none
  | _ => none

mutual

/-- Two objects are the same when their expressions are: a diagram by its vertices and its edges
as written, whatever its name. -/
partial def Ty.beq : Ty → Ty → Bool
  | .sym x, .sym y | .var x, .var y => x == y
  | .app t as, .app u bs => t == u && as.length == bs.length && (as.zip bs).all fun (a, b) => a.beq b
  | .row k r, .row k' s =>
    k == k' && r.length == s.length && (r.zip s).all fun ((l, a), (m, b)) => l == m && a.beq b
  | .exp a b, .exp c d => a.beq c && b.beq d
  | .dia k _ vs es, .dia k' _ ws fs =>
    k == k' && vs.length == ws.length && (vs.zip ws).all (fun ((l, a), (m, b)) => l == m && a.beq b)
      && es.length == fs.length && (es.zip fs).all fun ((s, t, e), (s', t', f)) => s == s' && t == t' && e.beq f
  | _, _ => false

/-- Two checked expressions are the same as written, with the same ends. -/
partial def Tm.beq : Tm Ty → Tm Ty → Bool
  | .id a, .id b => a.beq b
  | .seq f g, .seq f' g' => f.beq f' && g.beq g'
  | .sym s a b, .sym s' a' b' | .proj s a b, .proj s' a' b' | .inj s a b, .inj s' a' b' => s == s' && a.beq a' && b.beq b'
  | .defn h d xs a b, .defn h' d' ys a' b' =>
    h == h' && d == d' && xs.length == ys.length && (xs.zip ys).all (fun (x, y) => x.beq y) && a.beq a' && b.beq b'
  | .con t c a b, .con t' c' a' b' => t == t' && c == c' && a.beq a' && b.beq b'
  | .cone a b ls, .cone a' b' ls' | .case a b ls, .case a' b' ls' => a.beq a' && b.beq b' && legs ls ls'
  | .lit n a b, .lit n' a' b' => n == n' && a.beq a' && b.beq b'
  | .fold d a b ls, .fold d' a' b' ls' => d == d' && a.beq a' && b.beq b' && legs ls ls'
  | .map t a b fs, .map t' a' b' fs' => t == t' && a.beq a' && b.beq b' && fs.length == fs'.length && (fs.zip fs').all fun (f, g) => f.beq g
  | .at m src g e obs ars w f a b, .at m' src' g' e' obs' ars' w' f' a' b' =>
    m == m' && src == src' && g.beq g' && e.beq e' && w == w' && f.beq f' && a.beq a' && b.beq b'
      && obs.length == obs'.length && (obs.zip obs').all (fun ((o, x), (o', y)) => o == o' && x.beq y) && legs ars ars'
  | .ask a b, .ask a' b' | .ev a b, .ev a' b' => a.beq a' && b.beq b'
  | .run a b f, .run a' b' f' | .curry a b f, .curry a' b' f' => a.beq a' && b.beq b' && f.beq f'
  | .sub u f, .sub u' f' => u.beq u' && f.beq f'
  | .wk c f, .wk c' f' => c.beq c' && f.beq f'
  | .leg k _ l a b, .leg k' _ l' a' b' => k == k' && l == l' && a.beq a' && b.beq b'
  | .mediate k _ gs c ls a b, .mediate k' _ gs' c' ls' a' b' => k == k' && gs == gs' && c.beq c' && a.beq a' && b.beq b' && legs ls ls'
  | .split f a b, .split f' a' b' => f.beq f' && a.beq a' && b.beq b'
  | .foldM d k a b, .foldM d' k' a' b' => d == d' && mform k k' && a.beq a' && b.beq b'
  | .atM k src f a b, .atM k' src' f' a' b' => mform k k' && src == src' && f.beq f' && a.beq a' && b.beq b'
  | _, _ => false
where
  mform : MForm Ty → MForm Ty → Bool
    | .generic x, .generic y => x == y
    | .free d xs, .free d' ys => d == d' && xs.length == ys.length && (xs.zip ys).all fun (x, y) => x.beq y
    | .reduct n k, .reduct n' k' => n == n' && mform k k'
    | _, _ => false
  legs (ls ls' : List (Name × Tm Ty)) : Bool :=
    ls.length == ls'.length && (ls.zip ls').all fun ((l, f), (l', g)) => l == l' && f.beq g

end

/-- The object expression with expressions put for object symbols. Labels are untouched, so the
result is canonical. -/
partial def Ty.subst (σ : List (Name × Ty)) : Ty → Ty
  | .sym o => (σ.lookup o).getD (.sym o)
  | .var x => .var x
  | .app t args => .app t (args.map (Ty.subst σ))
  | .row k r => .row k (r.map fun (l, a) => (l, a.subst σ))
  | .exp a b => .exp (a.subst σ) (b.subst σ)
  -- An edge at a model keeps the objects of the model's source: they are not this sketch's.
  | .dia k n vs es => .dia k n (vs.map fun (l, a) => (l, a.subst σ)) (es.map fun (s, t, e) => (s, t, e.mapEnds (Ty.subst σ) (inner := id)))

/-- The same, with expressions that may have unknown parts. -/
partial def Ty.substP (σ : List (Name × PTy)) : Ty → PTy
  | .sym o => (σ.lookup o).getD (.sym o)
  | .var x => .var x
  | .app t args => .app t (args.map (Ty.substP σ))
  | .row k r => .row k (r.map fun (l, a) => (l, a.substP σ))
  | .exp a b => .exp (a.substP σ) (b.substP σ)
  | d@(.dia ..) => (d.subst (σ.filterMap fun (o, x) => x.toTy?.map ((o, ·)))).toPTy

/-- The object expression at an instance: expressions put for object variables, and `self`,
if given, for the data type `t` wherever it occurs. -/
partial def Ty.instP (σ : List (Name × PTy)) (self : Option (Name × PTy) := none) : Ty → PTy
  | .sym o => .sym o
  | .var x => (σ.lookup x).getD (.var x)
  | .app t args =>
    match self with
    | some (u, b) => if t == u then b else .app t (args.map (Ty.instP σ self))
    | none => .app t (args.map (Ty.instP σ self))
  | .row k r => .row k (r.map fun (l, a) => (l, a.instP σ self))
  | .exp a b => .exp (a.instP σ self) (b.instP σ self)
  -- A diagram mentions no object variable.
  | d@(.dia ..) => d.toPTy

/-- The same between closed expressions. -/
partial def Ty.inst (σ : List (Name × Ty)) (self : Option (Name × Ty) := none) : Ty → Ty
  | .sym o => .sym o
  | .var x => (σ.lookup x).getD (.var x)
  | .app t args =>
    match self with
    | some (u, b) => if t == u then b else .app t (args.map (Ty.inst σ self))
    | none => .app t (args.map (Ty.inst σ self))
  | .row k r => .row k (r.map fun (l, a) => (l, a.inst σ self))
  | .exp a b => .exp (a.inst σ self) (b.inst σ self)
  | d@(.dia ..) => d

def Ty.unit : Ty := .row .record []

def Ty.isUnit : Ty → Bool
  | .row .record [] => true
  | _ => false

/-- The pair of a context and an input: the record labelled 1 and 2. -/
def Ty.pair (e a : Ty) : Ty := .row .record [("1", e), ("2", a)]

/-- The context and the input of a pair. -/
def Ty.unpair? : Ty → Option (Ty × Ty)
  | .row .record [("1", e), ("2", a)] => some (e, a)
  | _ => none

/-- The components of a row labelled exactly 1, …, n with n positive, in that order. -/
def asTuple {α : Type} (row : List (Name × α)) : Option (List α) :=
  if row.isEmpty then none else (List.range row.length).mapM fun i => row.lookup (toString (i + 1))

def Tm.parts {τ : Type} : Tm τ → List (Tm τ)
  | .seq f g => f.parts ++ g.parts
  | f => [f]

/-- The expression in source form, without its ends, its objects printed by `ob`: as written,
weakenings and resolved names left implicit, a cone with all its legs. -/
partial def Tm.showWith {τ : Type} (ob : τ → String) : Tm τ → String
  | .id _ => "id"
  | f@(.seq _ _) => form "seq" (f.parts.map (Tm.showWith ob))
  | .sym n _ _ | .defn _ n _ _ _ | .con _ n _ _ => n
  | .proj l _ _ => "." ++ l
  | .inj l _ _ => l ++ "."
  | .cone _ _ legs => form "tupling" (legs.map fun (l, f) => form l [f.showWith ob])
  | .case _ _ legs => form "cases" (legs.map fun (l, f) => form l [f.showWith ob])
  | .lit n _ _ => toString n
  | .fold d _ _ legs => form "fold" (d :: legs.map fun (l, f) => form l [f.showWith ob])
  | .map t _ _ fs => form "map" (t :: fs.map (Tm.showWith ob))
  | .at m _ _ _ obs ars w f _ _ =>
    if !m.isEmpty then form "at" [m, f.showWith ob]
    else
      let binding (x : Name) := match obs.lookup x, ars.lookup x with
        | some a, _ => form x [ob a]
        | _, some g => form x [g.showWith ob]
        | none, none => x
      form "at" ["(" ++ " ".intercalate (w.map binding) ++ ")", f.showWith ob]
  | .ask .. => "ask"
  | .run _ _ f => form "run" [f.showWith ob]
  | .sub u f => form "sub" [u.showWith ob, f.showWith ob]
  | .wk _ f => f.showWith ob
  | .curry _ _ f => form "curry" [f.showWith ob]
  | .ev .. => "ev"
  | .leg k d l _ _ => form (match k with | .record => "leg" | .variant => "coleg") [d, l]
  | .mediate k d _ _ legs _ _ =>
    form "mediate" [form (match k with | .record => "cone" | .variant => "cocone") (d :: legs.map fun (l, f) => form l [f.showWith ob])]
  | .split f _ _ => form "split" [f.showWith ob]
  | .foldM d k _ _ => form "fold" [d, k.showWith ob]
  | .atM k _ f _ _ => form "at" [k.showWith ob, f.showWith ob]

mutual

/-- In source form; an unknown part is `_`. -/
partial def PTy.show : PTy → String
  | .unknown _ => "_"
  | .sym o | .var o | .app o [] => o
  | .app t args => form t (args.map PTy.show)
  | .row k r =>
    match k, asTuple r with
    | .record, some parts => form "tuple" (parts.map PTy.show)
    | _, _ => form k.show (r.map fun (l, a) => form l [a.show])
  | .exp a b => form "=>" [a.show, b.show]
  | .dia k n vs es => form k.limName [Ty.showDia n vs es]

partial def Ty.show (a : Ty) : String := a.toPTy.show

/-- A diagram as written: its name, or in place. -/
partial def Ty.showDia (n : Name) (vs : List (Name × Ty)) (es : List (Name × Name × Tm Ty)) : String :=
  if !n.isEmpty then n
  else form "diagram" (vs.map (fun (l, a) => form "vertex" [l, a.show]) ++ es.map fun (s, t, e) => form "edge" [s, t, e.showWith Ty.show])

end

def showEnds (a b : String) : String := form "->" [a, b]


/-- How an end is printed. -/
class ObShow (τ : Type) where
  showOb : τ → String

instance : ObShow Ty := ⟨Ty.show⟩
instance : ObShow PTy := ⟨PTy.show⟩

/-- The expression in source form, without its ends. -/
def Tm.show {τ : Type} [ObShow τ] (f : Tm τ) : String := f.showWith ObShow.showOb

/-- A diagram: labelled vertices, each an object, in canonical order, and edges, each an arrow of
the empty context between the objects of two vertices, in the order written. `name` is how it was
written: its name, or empty when written in place. -/
structure Diagram where
  name : Name
  vertices : List (Name × Ty)
  edges : List (Name × Name × Tm Ty)
deriving Inhabited

/-- Its limit (`record`) or colimit (`variant`): with no edge, the record or the variant of its
vertices, the discrete case. -/
def Diagram.ob (d : Diagram) (k : Former) : Ty :=
  if d.edges.isEmpty then .row k d.vertices else .dia k d.name d.vertices d.edges

def Diagram.show (d : Diagram) : String := Ty.showDia d.name d.vertices d.edges

/-- The diagram whose limit or colimit, as asked, the object is: a record or a variant is the
discrete one. -/
def Ty.diagram? (k : Former) : Ty → Option Diagram
  | .dia k' n vs es => if k == k' then some ⟨n, vs, es⟩ else none
  | .row k' r => if k == k' then some ⟨"", r, []⟩ else none
  | _ => none

/-- The forest rule: the legs at `given`, followed along the edges in the order written (against
them for a cocone, `back`), define a leg at every vertex they reach. The edges so used, by index,
each with the vertex it defines and the vertex it starts from; and the vertices not reached. -/
partial def Diagram.forest (d : Diagram) (given : List Name) (back : Bool) :
    List (Nat × Name × Name) × List Name :=
  let rec go (have_ : List Name) (used : List (Nat × Name × Name)) : List (Nat × Name × Name) × List Name :=
    let step := (d.edges.zipIdx).findSome? fun ((s, t, _), i) =>
      let (from_, to_) := if back then (t, s) else (s, t)
      if have_.contains from_ && !have_.contains to_ then some (i, to_, from_) else none
    match step with
    | some (i, to_, from_) => go (have_ ++ [to_]) (used ++ [(i, to_, from_)])
    | none => (used, d.vertices.filterMap fun (l, _) => if have_.contains l then none else some l)
  go given []

structure Law where
  name : Name
  src : Ty
  tgt : Ty
  lhs : Tm Ty
  rhs : Tm Ty
  seq : Nat := 0
  vars : List Name := []

/-- A definition. `seq` places it among the definitions, data types and theorems of the file,
in the order they were declared. -/
structure Def where
  name : Name
  src : Ty
  tgt : Ty
  body : Tm Ty
  seq : Nat := 0
  vars : List Name := []
  /-- The context the definition is in; the unit for the empty context. -/
  ctx : Ty := .unit
  /-- Accepted without proof of what it owes. -/
  admitted : Bool := false

/-- A theorem: an equation owed, proved by the prover from what was declared before it, or
admitted without proof. `steps` are its sides in order, two or more: the law is between the
first and the last, and each adjacent pair is a step. -/
structure Theorem where
  law : Law
  mode : RuleMode
  seq : Nat
  steps : List (Tm Ty)
  admitted : Bool := false
  /-- A realisation: its code, meaning, input and output readings, whose square the theorem is. -/
  realises : Option (List (Tm Ty)) := none
  /-- A projection: the realisations it uses, and its representation's types, reading and storing. -/
  projects : Option (List Name × Ty × Ty × Tm Ty × Tm Ty) := none

/-- The host of a sketch: for each object symbol the name of a host type, for each arrow symbol
the name of a host entry. -/
structure Host where
  obs : List (Name × Name)
  ars : List (Name × Name)

/-- A data type in a sketch, free on the law-free sketch `free`: the object expression of each
parameter sort, the object each other sort defines, and the constructors, by name in canonical
order, at the instantiated types. The object `o` and the constructor `c` extend the sketch as
the object symbol `o` and the arrow symbol `name.c`. -/
structure Data where
  name : Name
  free : Name
  params : List (Name × Ty)
  sorts : List (Name × Name)
  ctors : List (Name × Ty × Ty)
  seq : Nat := 0

def Data.defines (d : Data) (o : Name) : Bool := d.sorts.any (·.2 == o)

def Data.symbol (d : Data) (c : Name) : Name := d.name ++ "." ++ c

/-- A data type as a functor of its parameters: the initial algebra of its body, a variant, in
which the data type at its parameters is `self`. Each alternative is a constructor, from its
object to the data type, at every instance of the parameters. -/
structure PData where
  name : Name
  params : List Name
  ctors : List (Name × Ty)
  seq : Nat := 0

def PData.self (d : PData) : Ty := .app d.name (d.params.map .var)

def PData.show (d : PData) : String :=
  form "data" [d.name, "(" ++ " ".intercalate d.params ++ ")",
    (Ty.row .variant d.ctors).show]

/-- A data type free on a sketch with laws, at its object variables: the free model of `free` with
each parameter sort (one no arrow symbol goes into) at an object variable, by `binds`, and its one
other sort, `sort`, the data type itself. Its constructors are the sketch's arrow symbols, `name.s`,
each from its domain to the data type at the instance. -/
structure FData where
  name : Name
  params : List Name
  free : Name
  binds : List (Name × Name)
  sort : Name
  ctors : List (Name × Ty × Ty)
  seq : Nat := 0

def FData.self (d : FData) : Ty := .app d.name (d.params.map .var)

def FData.show (d : FData) : String :=
  form "data" [d.name, "(" ++ " ".intercalate d.params ++ ")", form "free" (d.free :: d.binds.map fun (p, x) => form p [x])]

/-- A checked sketch, each list in the order of declaration. An extension of `parent` has its
symbols and aliases first, `inherited` of each, and sees its definitions. -/
structure Sketch where
  name : Name
  parent : Option Name := none
  inherited : Nat × Nat × Nat := (0, 0, 0)
  /-- The laws it has from the sketch it extends, first among its laws. -/
  inheritedLaws : Nat := 0
  obs : List Name := []
  aliases : List (Name × Ty) := []
  ars : List (Name × Ty × Ty) := []
  defs : List Def := []
  laws : List Law := []
  host : Option Host := none
  datas : List Data := []
  diagrams : List Diagram := []
  theorems : List Theorem := []

/-- How many of its declarations are placed in the order of the file. -/
def Sketch.placed (sk : Sketch) : Nat :=
  sk.defs.length + sk.datas.length + sk.laws.length + sk.theorems.length

/-- The data type of the sketch that defines the object `o`. -/
def Sketch.dataOf (sk : Sketch) (o : Name) : Option Data := sk.datas.find? (·.defines o)

/-- A checked model: the object expression of the target for each object symbol of the source,
and the arrow expression, in the context `ctx`, for each arrow symbol, between the substituted
ends. -/
structure Morphism where
  name : Name
  src : Name
  tgt : Name
  ctx : Ty := .unit
  obs : List (Name × Ty)
  ars : List (Name × Tm Ty)
  /-- Between sketches: the symbols bound as written; every other goes to itself. -/
  written : Option (List Name) := none
  seq : Nat := 0

/-- A checked sketch as source text, in canonical form: an extension with only what it adds. -/
def Sketch.show (s : Sketch) : String :=
  let (iObs, iAliases, iArs) := s.inherited
  let ownObs := s.obs.drop iObs
  let obs := if ownObs.isEmpty then [] else [form "ob" ownObs]
  let aliases := (s.aliases.drop iAliases).map fun (n, a) => form "alias" [n, a.show]
  let ars := (s.ars.drop iArs).map fun (n, a, b) => form "ar" [n, showEnds a.show b.show]
  let vars (xs : List Name) := if xs.isEmpty then [] else [form (xs.headD "") (xs.drop 1)]
  let context (c : Ty) := if c.isUnit then [] else [form "in" [c.show]]
  let diagrams := s.diagrams.map fun d =>
    form "dia" (d.name :: d.vertices.map (fun (l, a) => form "vertex" [l, a.show])
      ++ d.edges.map fun (x, y, e) => form "edge" [x, y, e.show])
  let defs := s.defs.flatMap fun d =>
    form "def" (d.name :: vars d.vars ++ context d.ctx ++ [showEnds d.src.show d.tgt.show, d.body.show])
      :: (if d.admitted then [form "admit" [d.name]] else [])
  let laws := (s.laws.drop s.inheritedLaws).map fun l =>
    form "law" [l.name, showEnds l.src.show l.tgt.show, form "=" [l.lhs.show, l.rhs.show]]
  let host := s.host.toList.map fun h =>
    form "host" (h.obs.map (fun (o, t) => form "ob" [o, t]) ++ h.ars.map fun (a, e) => form "ar" [a, e])
  let datas := s.datas.map fun d =>
    form "data" [d.name, form "free" (d.free :: d.params.map fun (p, a) => form p [a.show]),
      form "at" (d.sorts.map fun (s, o) => form s [o])]
  let theorems := s.theorems.flatMap fun t =>
    let mode := match t.mode with
      | .forward => []
      | .both => ["both"]
      | .norule => ["norule"]
    (match t.realises, t.projects with
      | _, some (uses, ty, r, a, st) =>
        form "project" [t.law.name, form "use" uses, form "rep" [ty.show, r.show, form "read" [a.show], form "store" [st.show]]]
      | some [c, f, a, b], _ =>
        form "realises" [t.law.name, showEnds t.law.src.show t.law.tgt.show, form "code" [c.show], form "meaning" [f.show], form "input" [a.show], form "output" [b.show]]
      | _, _ => form "theorem" (t.law.name :: mode ++ vars t.law.vars
        ++ [showEnds t.law.src.show t.law.tgt.show, form "=" (t.steps.map Tm.show)]))
      :: (if t.admitted then [form "admit" [t.law.name]] else [])
  let opening := match s.name, s.parent with
    | "", _ => "(over"
    | n, some p => s!"(extend {n} {p}"
    | n, none => s!"(sketch {n}"
  "\n  ".intercalate (opening :: obs ++ aliases ++ ars ++ diagrams ++ host ++ datas ++ defs ++ laws ++ theorems) ++ ")"

def Morphism.show (m : Morphism) : String :=
  let shown (x : Name) := (m.written.map (·.contains x)).getD true
  form "model" ([m.name] ++ (if m.ctx.isUnit then [] else [form "in" [m.ctx.show]]) ++ [showEnds m.src m.tgt]
    ++ (m.obs.filter (shown ·.1)).map (fun (o, a) => form "ob" [o, a.show]) ++ (m.ars.filter (shown ·.1)).map fun (s, f) => form "ar" [s, f.show])

end Lawvere.Lang
