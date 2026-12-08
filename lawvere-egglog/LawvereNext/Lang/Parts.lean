import LawvereNext.Lang.Obligation

/-!
# The parts of checked terms

Every question about what a checked term reaches (which definitions it names, which models it is
at and through which images, which diagrams its objects hold and what their edges use, what
context a part is read in, what a data type's values may hold) is asked over one definition of
the immediate parts of a term, `Site.children`. Each part is reached by a step that says what it
is to the term: a sub-expression and the context it is read in, the expression or an image of a
model, an object, an edge, or what a name stands for. A pass chooses the steps it follows and
summarises what it meets, through `Site.universe` (every site reached, in order) or `Site.para` (a
summary built from the parts' summaries); nothing else recurses over checked terms to find
what they reach.
-/

namespace Lawvere.Lang

/-- What a traversal visits: an arrow expression, an object, the definition a name stands for, or
the objects of the constructors of a data type. -/
inductive Part where
  | tm (t : Tm Ty)
  | ty (a : Ty)
  | defn (d : Def)
  | data (name : Name) (doms : List Ty)

/-- A part, and the sketch its names are read in. -/
structure Site where
  sk : Name
  part : Part

/-- How a part is reached from the one it is part of. -/
inductive Via where
  /-- A sub-expression read in the same context. -/
  | same
  /-- A sub-expression read in another context: the part of `run`, in the context its source
  pairs off; of a weakening, the arrow a split tests and the arrow of `sub`, in the empty one. -/
  | moved
  /-- The part of `sub`, in the context its arrow goes into: what it reads of that context, it
  reads of this one through the arrow. -/
  | reindexed
  /-- The expression of `at`: at a model declared before read in the model's source, at a model
  in place a reference to a definition made here. -/
  | inner
  /-- An image of an arrow symbol at the model `at` is at, in place or declared before. -/
  | image (inPlace : Bool)
  /-- An object: an end of a node, and an argument, a field or a part of an exponential of an
  object. -/
  | ob
  /-- An object a node carries besides its ends: the instance of a definition, a context (of
  `at`, a cone, a weakening), the image of an object symbol at a model. -/
  | carried
  /-- The object at a vertex of a diagram. -/
  | vertex
  /-- An edge of a diagram: an arrow of the empty context. -/
  | edge
  /-- What a name stands for: the definition (its context, ends and body), or the objects of
  the constructors of the data type. -/
  | named
deriving BEq

namespace Via

/-- The term as written, with everything it carries, short of what its names stand for. -/
def written (v : Via) : Bool := !(v matches .named)

/-- The expressions of the term itself, in any context, and the images of a model written in
place: what it owes is in these. -/
def own (v : Via) : Bool := v matches .same | .moved | .reindexed | .image true

/-- The parts that read the context the term is read in when they read theirs. -/
def inContext (v : Via) : Bool := v matches .same | .reindexed | .image _

/-- The expressions as written, the expression of `at` among them: its sub-expressions. -/
def sub (v : Via) : Bool := v matches .same | .moved | .reindexed | .inner

def image? (v : Via) : Bool := v matches .image _

/-- The structure of an object: what its values are made of. -/
def object (v : Via) : Bool := v matches .ob | .vertex

end Via

/-- The file with the sketch as given in place of the one of its name, or after the others while it
is being declared. -/
def Checked.withSketch (env : Checked) (sk : Sketch) : Checked :=
  if env.sketches.any (·.name == sk.name) then
    { env with sketches := env.sketches.map fun s => if s.name == sk.name then sk else s }
  else { env with sketches := env.sketches ++ [sk] }

/-- Whether the file has data types free on sketches with laws: then models are terms, and the laws
of a sketch with laws and no host hold at every model of it that is lawful, as rules. -/
def Checked.structural (c : Checked) : Bool := !c.fdatas.isEmpty

/-- The sketch a model expression is a model of, and the image there of each of its object
symbols, in the order the sketch declares them. -/
def Checked.formObs (c : Checked) : MForm Ty → Except String (Name × List (Name × Ty))
  | .generic sk =>
    match c.sketch? sk with
    | some s => pure (sk, s.obs.map fun o => (o, .sym o))
    | none => throw s!"no sketch {sk}"
  | .free d inst => do
    let some fd := c.fdatas.find? (·.name == d)
      | throw s!"no data type {d} free on a sketch"
    let some fr := c.sketch? fd.free
      | throw s!"no sketch {fd.free}"
    let σ := fd.params.zip inst
    pure (fd.free, fr.obs.map fun o =>
      (o, if o == fd.sort then .app d inst else ((fd.binds.lookup o).bind (List.lookup · σ)).getD .unit))
  | .reduct m k => do
    let (t, kobs) ← c.formObs k
    let some mor := c.morphisms.find? (·.name == m)
      | throw s!"no model {m}"
    unless mor.tgt == t do throw s!"{m} is a model into {mor.tgt}, here at a model of {t}"
    pure (mor.src, mor.obs.map fun (o, a) => (o, a.subst kobs))

/-- A definition by its home sketch and name. -/
def Checked.defn? (c : Checked) (home d : Name) : Option (Sketch × Def) :=
  (c.sketch? home).bind fun sk => (sk.defs.find? (·.name == d)).map ((sk, ·))

/-- The immediate parts of a site, each with how it is reached: of a term, what it carries (the
instance of a definition, the contexts and the images of `at`), then its ends, then its parts,
then the context it is in when it carries one (a cone's, a weakening's); of an object, its parts,
a diagram's vertices then its edges, and the body of a data type it names. The expression of
`at` a model declared before and its context are read in the model's source; at a model in place
the expression is a reference made here. What a name stands for is looked up in
`env`. -/
def Site.children (env : Checked) (s : Site) : List (Via × Site) :=
  let here (v : Via) (p : Part) : Via × Site := (v, ⟨s.sk, p⟩)
  let tm (v : Via) (t : Tm Ty) := here v (.tm t)
  let ob (a : Ty) := here .ob (.ty a)
  let carry (a : Ty) := here .carried (.ty a)
  let legs (ls : List (Name × Tm Ty)) := ls.map (tm .same ·.2)
  match s.part with
  | .tm t =>
    let carried := match t with
      | .defn h d inst _ _ =>
        inst.map carry ++ ((env.defn? h d).map fun (_, dd) => (Via.named, (⟨h, .defn dd⟩ : Site))).toList
      | .at m src gam e obs ars _ _ _ _ =>
        [carry gam, (.carried, ⟨if m.isEmpty then s.sk else src, .ty e⟩)] ++ obs.map (carry ·.2)
          ++ ars.map (tm (.image m.isEmpty) ·.2)
      | .foldM _ k _ _ | .atM k _ _ _ _ => (formInst k).map carry
      | _ => []
    let context := match t with
      | .mediate _ _ _ cx _ _ _ | .wk cx _ => [carry cx]
      | _ => []
    let parts := match t with
      | .seq f g => [tm .same f, tm .same g]
      | .cone _ _ ls | .case _ _ ls | .fold _ _ _ ls | .mediate _ _ _ _ ls _ _ => legs ls
      | .map _ _ _ fs => fs.map (tm .same)
      | .curry _ _ f => [tm .same f]
      | .run _ _ f | .wk _ f | .split f _ _ => [tm .moved f]
      | .sub u f => [tm .moved u, tm .reindexed f]
      -- at a model in place, a reference made here (what it names is entered in its home)
      | .at m src _ _ _ _ _ f _ _ => [(.inner, ⟨if m.isEmpty then s.sk else src, .tm f⟩)]
      | .atM _ src f _ _ => [(.inner, ⟨src, .tm f⟩)]
      | _ => []
    carried ++ [ob t.src, ob t.tgt] ++ parts ++ context
  | .ty a =>
    match a with
    | .sym o =>
      ((env.sketch? s.sk).bind (·.dataOf o)).toList.map fun d => here .named (.data d.name (d.ctors.map (·.2.1)))
    | .var _ => []
    | .app t args =>
      args.map ob ++ ((env.datas.find? (·.name == t)).map fun d => (Via.named, (⟨"", .data t (d.ctors.map (·.2))⟩ : Site))).toList
    | .row _ r => r.map (ob ·.2)
    | .exp x y => [ob x, ob y]
    | .dia _ _ vs es => vs.map (here .vertex <| .ty ·.2) ++ es.map fun (_, _, e) => tm .edge e
  | .defn d => [tm .same d.body, ob d.ctx, ob d.src, ob d.tgt]
  | .data _ doms => doms.map ob
where
  formInst : MForm Ty → List Ty
    | .generic _ => []
    | .free _ inst => inst
    | .reduct _ k => formInst k

/-- What a name stands for, once entered, is not entered again. -/
def Site.key : Site → Option (Name × Name)
  | ⟨sk, .defn d⟩ => some (sk, d.name)
  | ⟨sk, .data n _⟩ => some (sk, "data " ++ n)
  | _ => none

/-- Every site reached from the roots along the steps `follow` admits, depth first, each before
its parts; what a name stands for once (data types are recursive, and definitions shared). -/
partial def Site.universe (env : Checked) (follow : Via → Bool) (roots : List Site) : List Site :=
  go roots [] []
where
  go : List Site → List (Name × Name) → List Site → List Site
    | [], _, acc => acc.reverse
    | s :: rest, seen, acc =>
      let next := (s.children env).filterMap fun (v, c) =>
        if follow v && (c.key.all (!seen.contains ·)) then some c else none
      go (next ++ rest) (seen ++ next.filterMap Site.key) (s :: acc)

/-- The summary of a site by `alg` from those of its parts along `follow`, inner ones first; what a
name stands for is not entered. -/
partial def Site.para {β : Type} [Inhabited β] (env : Checked) (follow : Via → Bool) (alg : Site → List β → β)
    (s : Site) : β :=
  alg s ((s.children env).filterMap fun (v, c) => if follow v && v != .named then some (c.para env follow alg) else none)

def Site.tm? : Site → Option (Tm Ty)
  | ⟨_, .tm t⟩ => some t
  | _ => none

def Site.ty? : Site → Option Ty
  | ⟨_, .ty a⟩ => some a
  | _ => none

/-- The sites of an expression along `follow`, read on its own: nothing a name stands for. -/
def Tm.sites (follow : Via → Bool) (t : Tm Ty) : List Site := Site.universe {} follow [⟨"", .tm t⟩]

/-- The same of an object. -/
def Ty.sites (follow : Via → Bool) (a : Ty) : List Site := Site.universe {} follow [⟨"", .ty a⟩]

/-- What the nodes of the expression's own expressions give (`Via.own`), inner ones first. -/
def Tm.ownSummary {β : Type} (here : Tm Ty → List β) (t : Tm Ty) : List β :=
  Site.para {} Via.own (fun s below => below.flatten ++ (s.tm?.map here).getD []) ⟨"", .tm t⟩

/-- Every expression the sites are made of, as far as they go: their sub-expressions, the images of
each model they are at, and the expressions in the edges of every diagram in every object at
them. What they name or are at, they use. -/
def Site.uses (roots : List Site) : List (Tm Ty) := (Site.universe {} Via.written roots).filterMap Site.tm?

/-- The declared models the sites are at through model expressions, as far as they go. -/
def Site.models (roots : List Site) : List Name :=
  ((Site.uses roots).flatMap fun
    | .foldM _ k _ _ | .atM k _ _ _ _ => k.models
    -- a model declared before, written `(at M f)`
    | .at m .. => if m.isEmpty then [] else [m]
    | _ => []).eraseDups

/-- Every sub-expression with its ends, outermost first: the expression of `at` among them, the
images of a model not, weakenings left implicit. -/
def Tm.subterms (t : Tm Ty) : List (Tm Ty) :=
  (t.sites Via.sub).filterMap fun s => match s.tm? with
    | some (.wk ..) => none
    | u => u

/-- The ends of every sub-expression, one per line: what an evaluator reads off a checked body. -/
def Tm.showAllEnds (f : Tm Ty) : String :=
  "\n".intercalate (f.subterms.map fun g => s!"{g.show} : {showEnds g.src.show g.tgt.show}")

/-- Whether a part read in the expression's context (`Via.inContext`) satisfies `reads`. -/
def Tm.readsWith (reads : Tm Ty → Bool) (t : Tm Ty) : Bool :=
  (t.sites Via.inContext).any fun s => (s.tm?.map reads).getD false

/-- Whether a diagram (or a split, whose parts are diagrams) is at the ends of the definition or of
any of its sub-expressions: at a model whose images read a context, its edges would be at a
stage. -/
def Def.holdsDiagram (d : Def) : Bool :=
  (Site.universe {} (fun v => v.written && !v.image? && v != .carried) [⟨"", .defn d⟩]).any fun s =>
    match s.part with
    | .ty (.dia ..) | .tm (.split ..) => true
    | _ => false

/-- The diagram with edges a site is, if it is one. -/
def Site.diagram? (s : Site) : Option Diagram :=
  match s.part with
  | .ty (.dia _ n vs es) => some ⟨n, vs, es⟩
  | _ => none

/-- Whether `p` holds of an object reached along `follow`. -/
def Ty.holdsAlong (follow : Via → Bool) (p : Ty → Bool) (a : Ty) : Bool :=
  (a.sites follow).any fun s => (s.ty?.map p).getD false

/-- Whether `p` holds somewhere in what the values of the object are made of (`Via.object`). -/
def Ty.holds : (Ty → Bool) → Ty → Bool := Ty.holdsAlong Via.object

/-- Whether the data type `t` occurs in the object. -/
def Ty.mentions (t : Name) : Ty → Bool := Ty.holds fun | .app u _ => u == t | _ => false

/-- Whether an exponential occurs in the object. -/
def Ty.hasExp : Ty → Bool := Ty.holds (· matches .exp ..)

/-- Whether an object variable occurs in the object. -/
def Ty.hasVar : Ty → Bool := Ty.holds (· matches .var _)

/-- The diagrams with edges in the object, at any depth of what its values are made of. -/
def Ty.diagrams (a : Ty) : List Diagram := (a.sites Via.object).filterMap Site.diagram?

end Lawvere.Lang
