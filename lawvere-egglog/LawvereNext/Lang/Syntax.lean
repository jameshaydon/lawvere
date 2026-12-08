import LawvereNext.Lang.SExp

/-!
# The raw syntax

The language's abstract syntax as plain data: names are strings, nothing is indexed by a type,
and nothing has been checked. Each node keeps the position it was read at. A name in an object
expression is an object symbol or an alias, and a name in an arrow expression is an arrow
symbol or an earlier definition: the checker decides which.
-/

namespace Lawvere.Lang

abbrev Name := String

/-- The two ways a row gives an object: its record, a limit, and its variant, a colimit. -/
inductive Former where
  | record
  | variant
deriving Inhabited, BEq

def Former.show : Former → String
  | .record => "record"
  | .variant => "variant"

mutual

/-- Object expressions. The tuple is sugar for the record labelled 1, 2, …; `app` is a data
type at objects; `lim` is the limit (`record`) or the colimit (`variant`) of a diagram. -/
inductive Ob where
  | name (p : Pos) (n : Name)
  | app (p : Pos) (n : Name) (args : List Ob)
  | row (p : Pos) (k : Former) (row : List (Name × Ob))
  | tuple (p : Pos) (parts : List Ob)
  /-- The exponential `(=> P B)`. -/
  | exp (p : Pos) (arg res : Ob)
  | lim (p : Pos) (k : Former) (d : DiaRef)

/-- A diagram: a name declared by `dia`, or one written in place, its vertices each a label with
an object and its edges each a source and a target label with an arrow. -/
inductive DiaRef where
  | name (p : Pos) (n : Name)
  | inline (p : Pos) (vertices : List (Pos × Name × Ob)) (edges : List (Pos × Name × Name × Ar))

/-- Arrow expressions, point-free. `source` and `target` give an end of an expression where the
checker cannot find it. A numeral is a constant of the host; a fold with legs goes out of the
object `d` that a data type of the sketch defines; `along` is an expression over the source of
the model `m`, standing for it at the model; `atIn` is the definition `d` at the model written
in place, each binding an object or an arrow expression, read once the source is known. -/
inductive Ar where
  | id (p : Pos)
  | seq (p : Pos) (parts : List Ar)
  | name (p : Pos) (n : Name)
  | proj (p : Pos) (l : Name)
  | cone (p : Pos) (legs : List (Name × Ar))
  | inj (p : Pos) (l : Name)
  | case (p : Pos) (legs : List (Name × Ar))
  | source (p : Pos) (a : Ob) (f : Ar)
  | target (p : Pos) (b : Ob) (f : Ar)
  | lit (p : Pos) (n : Nat)
  | fold (p : Pos) (d : Name) (legs : List (Name × Ar))
  /-- The fold out of the data type `d` given by an algebra. -/
  | foldAlg (p : Pos) (d : Name) (alg : Ar)
  /-- The action of the data type `d` on arrows, one for each of its parameters. -/
  | map (p : Pos) (d : Name) (fs : List Ar)
  | along (p : Pos) (m : Name) (f : Ar)
  | atIn (p : Pos) (binds : List (Name × SExp)) (d : Name)
  /-- The generic point of the context, from any object. -/
  | ask (p : Pos)
  /-- The transpose: `f` in context `E` from `A` is the base arrow from `(tuple E A)`. -/
  | run (p : Pos) (f : Ar)
  /-- `f`, in context `E'`, reindexed along the base arrow `u` from the context to `E'`. -/
  | sub (p : Pos) (u f : Ar)
  | curry (p : Pos) (f : Ar)
  | ev (p : Pos)
  /-- `(leg D l)` (`record`) or `(coleg D l)` (`variant`). -/
  | leg (p : Pos) (k : Former) (d : DiaRef) (l : Name)
  /-- `(mediate (cone D (l f) …))` (`record`) or `(mediate (cocone D (l f) …))` (`variant`): the legs
  given, the others found along the edges. -/
  | mediate (p : Pos) (k : Former) (d : DiaRef) (legs : List (Name × Ar))
  /-- `(split f)`, for `f` into a variant: into the variant of the pullbacks of `f` along its injections. -/
  | split (p : Pos) (f : Ar)
  /-- `(at K f)` for a model expression `K` written as a form: `f`, an expression of the sketch `K`
  is a model of, at it. -/
  | atM (p : Pos) (k : MExp) (f : Ar)
  /-- `(lift t)`, in a file of the formal kernel: the mediator of a free functor, from `(seq A Free)` to K
  for `t` from A to K's object at the parameter sort. -/
  | lift (p : Pos) (t : Ar)
  /-- `(map G f)` for a functor expression `G` written in place, in a file of the formal kernel. -/
  | mapF (p : Pos) (g : Ob) (f : Ar)

/-- A model expression, wherever a model is expected: inside `over S` the generic model `id`; a
declared model, or a free data type at objects; the reduct of the last along the models before it. -/
inductive MExp where
  | generic (p : Pos)
  | name (p : Pos) (n : Name)
  | app (p : Pos) (n : Name) (args : List Ob)
  | seq (p : Pos) (parts : List MExp)

end

instance : Inhabited Ob := ⟨.name default ""⟩
instance : Inhabited Ar := ⟨.id default⟩
instance : Inhabited MExp := ⟨.generic default⟩

/-- How a theorem, once proved, is used in later proofs: left to right, both ways, or not. -/
inductive RuleMode where
  | forward
  | both
  | norule
deriving Inhabited, BEq

/-- What a sketch is made of. -/
inductive Item where
  | ob (p : Pos) (n : Name)
  | ar (p : Pos) (n : Name) (dom cod : Ob)
  | law (p : Pos) (n : Name) (ends : Option (Ob × Ob)) (lhs rhs : Ar)
  | alias (p : Pos) (n : Name) (a : Ob)
  /-- A definition, with the object variables it lists and its context, if not the empty one. -/
  | defn (p : Pos) (n : Name) (vars : List Name) (ctx : Option Ob) (dom cod : Ob) (body : Ar)
  /-- The data type `n`, free on the sketch `free`: an object expression for each parameter sort,
  and for each other sort the name of the object it defines. -/
  | data (p : Pos) (n : Name) (free : Name) (params : List (Name × Ob)) (sorts : List (Name × Name))
  /-- An equation owed: stated, and proved by the prover from what precedes it. With more than
  two sides it is a chain, each adjacent pair a step. -/
  | theorem (p : Pos) (n : Name) (mode : RuleMode) (vars : List Name) (ends : Option (Ob × Ob)) (sides : List Ar)
  /-- The theorem or definition `n` is accepted without proof. -/
  | admit (p : Pos) (n : Name)
  /-- `(realises n (code c) (meaning f) (input a) (output b))`: the program `c` computes `f` on what
  the readings `a` and `b` give, the square `c ; b = a ; f`. -/
  | realises (p : Pos) (n : Name) (ends : Option (Ob × Ob)) (code meaning input output : Ar)
  /-- `(project n (use r …) (rep T R (read a) (store s)))`: what `lawvere run --using n` executes, the
  realisations `r …`, values of `T` stored in `R` by `s` and read back by `a`; it owes `s ; a = id`. -/
  | project (p : Pos) (n : Name) (uses : List Name) (t r : Ob) (read store : Ar)
  /-- A diagram, named. -/
  | dia (p : Pos) (n : Name) (vertices : List (Pos × Name × Ob)) (edges : List (Pos × Name × Name × Ar))

def Item.pos : Item → Pos
  | .ob p _ | .ar p _ _ _ | .law p _ _ _ _ | .alias p _ _ | .defn p _ _ _ _ _ _ | .data p _ _ _ _
  | .theorem p _ _ _ _ _ | .admit p _ | .dia p _ _ _ | .realises p _ _ _ _ _ _ | .project p _ _ _ _ _ _ => p

/-- A binding `(ob o x)` or `(ar s x)` of a symbol, in a host or a morphism. -/
structure Binding (α : Type) where
  pos : Pos
  symbol : Name
  image : α

/-- Top-level declarations: a sketch; an extension of one by symbols; aliases, definitions, data
types and theorems over a sketch declared earlier (over the sketch with the empty name: items
written at the top level); a data type as a functor of its parameters; the host of a sketch,
binding its symbols to names of host types and host entries; a model, its images in a context
if one is given; a closed arrow of a hosted sketch to evaluate; a law of a model to evaluate at a
sample. -/
inductive Decl where
  | sketch (p : Pos) (n : Name) (items : List Item)
  | extend (p : Pos) (n base : Name) (items : List Item)
  | over (p : Pos) (n : Name) (items : List Item)
  | data (p : Pos) (n : Name) (params : List Name) (body : Ob)
  /-- The data type `n` at its object variables: the free model of the sketch `free` with laws, each
  parameter sort given an object. -/
  | dataFree (p : Pos) (n : Name) (params : List Name) (free : Name) (binds : List (Name × Ob))
  | host (p : Pos) (n : Name) (obs ars : List (Binding Name))
  | model (p : Pos) (n : Name) (ctx : Option Ob) (src tgt : Name) (obs : List (Binding Ob)) (ars : List (Binding Ar))
  | eval (p : Pos) (sketch : Name) (f : Ar)
  | test (p : Pos) (model law : Name) (sample : Ar)
  /-- `(functor N (-> C D) F)`: the functor expression `F` from the category `C` (`Base` or the models of
  a sketch) to `D`, named; read as an object expression, given its meaning by the formal checker. -/
  | functor (p : Pos) (n : Name) (dom cod : Name) (body : Ob)

/-- An arrow expression read where a model expression stands (the argument of `fold` at a data
type free on a sketch): `id`, a name, and `(seq …)` of those. -/
partial def Ar.toMExp? : Ar → Option MExp
  | .id p => some (.generic p)
  | .name p n => some (.name p n)
  | .seq p parts@(_ :: _) => .seq p <$> parts.mapM Ar.toMExp?
  | _ => none

/-! ## Printing back in source form -/

/-- A form: a head and its arguments in parentheses. -/
def form (head : String) (args : List String) : String :=
  "(" ++ " ".intercalate (head :: args) ++ ")"

def Former.limName : Former → String
  | .record => "lim"
  | .variant => "colim"

mutual

partial def Ob.show : Ob → String
  | .name _ n => n
  | .app _ n args => form n (args.map Ob.show)
  | .row _ k r => form k.show (r.map fun (l, a) => form l [a.show])
  | .tuple _ parts => form "tuple" (parts.map Ob.show)
  | .exp _ a b => form "=>" [a.show, b.show]
  | .lim _ k d => form k.limName [d.show]

partial def DiaRef.show : DiaRef → String
  | .name _ n => n
  | .inline _ vs es =>
    form "diagram" (vs.map (fun (_, l, a) => form "vertex" [l, a.show]) ++ es.map fun (_, s, t, f) => form "edge" [s, t, f.show])

partial def Ar.show : Ar → String
  | .id _ => "id"
  | .seq _ parts => form "seq" (parts.map Ar.show)
  | .name _ n => n
  | .proj _ l => "." ++ l
  | .cone _ legs => form "tupling" (legs.map fun (l, f) => form l [f.show])
  | .inj _ l => l ++ "."
  | .case _ legs => form "cases" (legs.map fun (l, f) => form l [f.show])
  | .source _ a f => form "from" [a.show, f.show]
  | .target _ b f => form "to" [b.show, f.show]
  | .lit _ n => toString n
  | .fold _ d legs => form "fold" (d :: legs.map fun (l, f) => form l [f.show])
  | .foldAlg _ d alg => form "fold" [d, alg.show]
  | .map _ d fs => form "map" (d :: fs.map Ar.show)
  | .along _ m f => form "at" [m, f.show]
  | .atIn _ binds d => form "at" ["(" ++ " ".intercalate (binds.map fun (x, e) => form x [e.show]) ++ ")", d]
  | .ask _ => "ask"
  | .run _ f => form "run" [f.show]
  | .sub _ u f => form "sub" [u.show, f.show]
  | .curry _ f => form "curry" [f.show]
  | .ev _ => "ev"
  | .leg _ k d l => form (match k with | .record => "leg" | .variant => "coleg") [d.show, l]
  | .mediate _ k d legs =>
    form "mediate" [form (match k with | .record => "cone" | .variant => "cocone") (d.show :: legs.map fun (l, f) => form l [f.show])]
  | .split _ f => form "split" [f.show]
  | .atM _ k f => form "at" [k.show, f.show]
  | .lift _ t => form "lift" [t.show]
  | .mapF _ g f => form "map" [g.show, f.show]

partial def MExp.show : MExp → String
  | .generic _ => "id"
  | .name _ n => n
  | .app _ n args => form n (args.map Ob.show)
  | .seq _ parts => form "seq" (parts.map MExp.show)

end

end Lawvere.Lang
