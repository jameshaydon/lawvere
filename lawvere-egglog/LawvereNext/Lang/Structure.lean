import LawvereNext.Lang.Patterns

/-!
# Structure: models as terms, and the principles of free models with laws

In a file with data types free on sketches, a model is a term: the constructor of its sketch's
models applied to the images of the symbols, so that a model's operations are functions of the
model. Beside Emit's recipe, each declaration gives by a fixed recipe:

- a sketch: the constructor of its models; two of its models at the same objects asked to have
  equal images (equal, they are one model by congruence); and, when every arrow symbol goes from
  a record of sorts into one sort, its carrier, the homomorphisms between its models: the
  identity, a composite, one computation rule for each arrow symbol, and one earned by its
  equations when uniqueness asks. Its laws and the theorems proved over it are rules at each of
  its lawful models (`Checked.theory`); its generic model is lawful in the theory of what is
  stated over it;
- a data type free on a sketch: its object, its constructors, its free model, lawful by
  construction, and its fold at a model, typed only into a lawful one and a homomorphism from the
  free model at the model's parameters; and uniqueness: a goal out of it both sides of which are
  homomorphisms into one model is the goals after the constructors out of the parameters;
- a model between sketches, once admitted: the reduct of a model along it, written out, lawful
  when the model is; a homomorphism of models one of their reducts, when it sends sorts to sorts.

Nothing builds a model but the program, the reducts it names written out, and the free model at
the parameters of a fold it names. Each rule is tagged `%`, its family, then the mangled names it
is made for, separated by dots: no mangled name contains `%` or a dot, so no tag of the recipe is
another's or a law's.
-/

namespace Lawvere.Lang

/-- The declarations of every theory of such a file, after the prelude. -/
def structPrelude : List String :=
  ["(sort Model)", "(relation Lawful (Model))", "(relation Hom (Arr Model Model))", "(relation HomAsk (Arr Model Model))",
   -- the statement of the run and, as it is compared, its legs and its uncurried components
   "(relation Root (Arr Arr))",
   ruleCmd "%root-legs" "goal" [.app "Root" [.var "l", .var "r"], .app "Goal" [.var "l", .var "r"], .ty (.var "l") (.var "a") (.prod (.var "b") (.var "c"))]
     [.app "Root" [.app "Comp" [.var "l", .fst (.var "b") (.var "c")], .app "Comp" [.var "r", .fst (.var "b") (.var "c")]],
      .app "Root" [.app "Comp" [.var "l", .snd (.var "b") (.var "c")], .app "Comp" [.var "r", .snd (.var "b") (.var "c")]]],
   let unc (x : E) := E.app "Comp" [.pair (.app "Comp" [.fst (.var "a") (.var "p"), x]) (.snd (.var "a") (.var "p")), .apply (.var "p") (.var "b")]
   ruleCmd "%root-exp" "goal" [.app "Root" [.var "l", .var "r"], .app "Goal" [.var "l", .var "r"], .ty (.var "l") (.var "a") (.exp (.var "p") (.var "b"))]
     [.app "Root" [unc (.var "l"), unc (.var "r")]]]

/-- A model of a sketch as a pattern: its object symbols the variables `o-…`, each but those
`shared` suffixed with `tag`, and its arrow symbols `s-…` suffixed with `tag`, each typed. -/
structure MPat where
  term : E
  obs : List E
  ars : List E
  typing : List E

def Sketch.modelPat (c : Checked) (sk : Sketch) (tag : String) (shared : Name → Bool := fun _ => true) :
    Except String MPat := do
  let ob (o : Name) : E := .var (schematicOb o ++ (if shared o then "" else tag))
  let σ := sk.obs.map fun o => (schematicOb o, ob o)
  let sc := Scope.schematic c sk
  let ar (s : Name) : E := .var (schematicAr s ++ tag)
  let typing ← sk.ars.mapM fun (s, a, b) => do pure (E.ty (ar s) ((← obE sc a).subst σ) ((← obE sc b).subst σ))
  let obs := sk.obs.map ob
  let ars := sk.ars.map (ar ·.1)
  pure ⟨.app (modelName sk.name) (obs ++ ars), obs, ars, typing⟩

/-- A head into a record of `n` objects, nested to the right as the prover's records are: the cone
of the parts, or one part, or for none any arrow into the unit. -/
def pairPat : List E → E
  | [] => .var "u"
  | [v] => v
  | v :: rest => .pair v (pairPat rest)

/-- The homomorphism rules of the sketch's models, when it has a carrier: for a homomorphism `h`
from A to B, the identity at the parameters, at each arrow symbol `s` after `s` of A at a head
(the parts in the carrier each followed by `h`), `s` of B; the identity of every model and a
composite of two; and, asked, a homomorphism earned by its equations, one for each arrow symbol. -/
def Checked.homCmds (c : Checked) (sk : Sketch) : Except String (List String) := do
  let (some car, _) := sk.carrierIx
    | pure []
  let carrier := sk.obs.getD car ""
  let a ← sk.modelPat c "a" (· != carrier)
  let b ← sk.modelPat c "b" (· != carrier)
  let (ca, cb) := (a.obs.getD car .one, b.obs.getD car .one)
  let (h, am, bm) := (E.var "h", E.var "A__", E.var "B__")
  let both := [E.eq am a.term, .eq bm b.term] ++ a.typing ++ b.typing
  let hom := E.app "Hom" [h, am, bm]
  let sc := Scope.schematic c sk
  let σa := sk.obs.map fun o => (schematicOb o, if o == carrier then ca else E.var (schematicOb o))
  -- each arrow symbol: its domain's sorts, as objects of A
  let symbols ← sk.ars.zipIdx.mapM fun ((s, dom, _), i) => do
    let some sorts := sk.sortsOf dom
      | throw s!"the arrow symbol {s} does not go from a record of sorts"
    let objs ← sorts.mapM fun o => do pure ((← obE sc (.sym o)).subst σa, o == carrier)
    pure (s, i, objs)
  let compute := symbols.map fun (s, i, objs) =>
    let vs := (List.range objs.length).map fun j => E.var s!"v{j}"
    let typing := if objs.isEmpty then [E.ty (.var "u") (.var "g") .one]
      else (vs.zip objs).map fun (v, (o, _)) => E.ty v (.var "g") o
    let after := (vs.zip objs).map fun (v, (_, inCarrier)) => if inCarrier then E.ap h v else v
    let (sA, sB) := (a.ars.getD i .one, b.ars.getD i .one)
    ruleCmd s!"%hom.{mangle sk.name}.at.{mangle s}" "ev"
      (both ++ [hom, .eq (.var "t__") (.ap h (.ap sA (pairPat vs))), E.ty h ca cb] ++ typing)
      [.union (.var "t__") (.ap sB (if objs.isEmpty then .var "u" else pairPat after))]
  -- the equation of each arrow symbol, for a homomorphism earned
  let equations := symbols.map fun (_, i, objs) =>
    let (sA, sB) := (a.ars.getD i .one, b.ars.getD i .one)
    let os := objs.map (·.1)
    let leg (j : Nat) (inCarrier : Bool) := E.comp (projE os j) (if inCarrier then h else .idA (os.getD j .one))
    let acting := match objs with
      | [] => sB
      | [(_, inCarrier)] => E.comp (if inCarrier then h else .idA (os.getD 0 .one)) sB
      | _ => .app "Comp" [coneE (prodE os) (objs.zipIdx.map fun ((_, k), j) => leg j k), sB]
    (E.app "Comp" [sA, h], acting)
  let asked := E.app "HomAsk" [h, am, bm]
  let one ← sk.modelPat c "a"
  let third ← sk.modelPat c "c" (· != carrier)
  pure (compute ++
    [ruleCmd s!"%hom.{mangle sk.name}.id" "typing" ([E.eq am one.term] ++ one.typing) [.app "Hom" [.idA (one.obs.getD car .one), am, am]],
     ruleCmd s!"%hom.{mangle sk.name}.comp" "typing"
       (both ++ [.eq (.var "C__") third.term] ++ third.typing
         ++ [.eq (.var "k") (.app "Comp" [h, .var "h2"]), hom, .app "Hom" [.var "h2", bm, .var "C__"]])
       [.app "Hom" [.var "k", am, .var "C__"]],
     ruleCmd s!"%hom.{mangle sk.name}.owed" "typing" (both ++ [asked, E.ty h ca cb])
       (equations.map fun (l, r) => .app "Ask" [l, r]),
     ruleCmd s!"%hom.{mangle sk.name}.proved" "typing" (both ++ [asked, E.ty h ca cb] ++ equations.map fun (l, r) => E.eq l r)
       [hom]])

/-- What a sketch's models have in every theory of the file: their constructor; two models at the
same objects asked, image by image, to be one; the lawfulness of every model of a sketch with no
law; its homomorphisms. -/
def Checked.modelCmds (c : Checked) (sk : Sketch) : Except String (List String) := do
  let one ← sk.modelPat c "1"
  let two ← sk.modelPat c "2"
  let (m1, m2) := (E.var "M1__", E.var "M2__")
  let ctor := constructorCmd (modelName sk.name) (sk.obs.map (fun _ => "Ob") ++ sk.ars.map fun _ => "Arr") "Model"
  let same := (one.ars.zip two.ars).zipIdx.map fun ((x, y), i) =>
    ruleCmd s!"%model.{mangle sk.name}.same.{i}" "typing"
      ([E.eq m1 one.term, .eq m2 (.app (modelName sk.name) (one.obs ++ two.ars))] ++ one.typing ++ two.typing ++ [.app "!=" [x, y]])
      [.app "Ask" [x, y]]
  let lawFree := if sk.laws.isEmpty then [ruleCmd s!"%model.{mangle sk.name}.lawful" "typing" ([E.eq m1 one.term] ++ one.typing) [.app "Lawful" [m1]]] else []
  pure (ctor :: same ++ lawFree ++ (← c.homCmds sk))

/-- The free model of the data type at the variables `xs`, as a term. -/
def FData.freeAt (d : FData) (fr : Sketch) (xs : List E) : E :=
  let σ := d.params.zip xs
  let tE := E.app ("T." ++ mangle d.name) xs
  .app (modelName d.free) (fr.obs.map (fun o =>
      if o == d.sort then tE else (((d.binds.lookup o).bind (List.lookup · σ))).getD .one)
    ++ fr.ars.map fun (s, _) => .app (fctorName d.name s) xs)

/-- What a data type free on a sketch gives: its object and constructors; its free model, lawful;
its fold at a model, typed only into a lawful model, of the base when its images are, the same at
every stage, and a homomorphism from the free model at the model's parameters; and uniqueness:
two homomorphisms from the free model into one model are asked to agree after each constructor
out of the parameters (generators and constants), and when they do they are equal; one side a
homomorphism, the other asked to earn it. -/
def Checked.fdataCmds (c : Checked) (d : FData) : Except String (List String) := do
  let some fr := c.sketch? d.free
    | throw s!"no sketch {d.free}"
  let sc := Scope.schematic c { name := "" }
  let xs := d.params.map (E.var ∘ schematicVar)
  let ctors ← d.ctors.flatMapM fun (k, dom, cod) => do
    pure (arrowCmds (fctorName d.name k) (d.params.map schematicVar) [] (← obE sc dom) (← obE sc cod))
  let k ← fr.modelPat c ""
  let ix (o : Name) := (fr.obs.findIdx? (· == o)).getD 0
  let pars := d.params.map fun x => k.obs.getD (ix (((d.binds.find? (·.2 == x)).map (·.1)).getD "")) .one
  let carrier := k.obs.getD (ix d.sort) .one
  let (km, f) := (E.var "K__", E.var "f")
  let fold := E.app (foldMName d.name) [km]
  let atK := [E.eq km k.term] ++ k.typing
  let free := d.freeAt fr xs
  let tE := E.app ("T." ++ mangle d.name) xs
  let (l, r, b, fm) := (E.var "l", E.var "r", E.var "B__", E.var "F__")
  -- the model the two sides go into: at the parameters of the free model, at its own carrier
  let bp ← fr.modelPat c "b" (· != d.sort)
  let σ := (d.binds.map fun (o, x) => (schematicOb o, E.var (schematicVar x)))
  let into := [E.eq b (bp.term.subst σ)] ++ bp.typing.map (·.subst σ)
  let goal := [E.app "Goal" [l, r], .ty l tE (.var "cc"), .eq fm free] ++ into
  let gens := (d.ctors.zip fr.ars).filterMap fun ((s, _), (_, a, _)) =>
    if ((fr.sortsOf a).getD []).contains d.sort then none else some (E.app (fctorName d.name s) xs)
  let after (g x : E) := E.app "Comp" [g, x]
  pure ([obCmdFor d] ++ ctors ++ [constructorCmd (foldMName d.name) ["Model"]]
    ++ [ruleCmd s!"%free.{mangle d.name}.lawful" "typing" [.eq fm free] [.app "Lawful" [fm]],
        ruleCmd s!"%ty-{foldMName d.name}" "typing" (atK ++ [.eq f fold, .app "Lawful" [km]])
          [.ty f (.app ("T." ++ mangle d.name) pars) carrier],
        ruleCmd s!"%pure-{foldMName d.name}" "typing" (atK ++ [.eq f fold] ++ k.ars.map E.pure) [.pure f],
        ruleCmd s!"%wk-{foldMName d.name}" "ev" (atK ++ [.eq (.var "w") (.wk fold)] ++ k.ars.map E.pure) [.union (.var "w") fold],
        ruleCmd s!"%homfold.{mangle d.name}" "typing" (atK ++ [.eq f fold, .app "Lawful" [km], .ty f (.var "s") (.var "t")])
          [.app "Hom" [f, d.freeAt fr pars, km]],
        ruleCmd s!"%uniq.{mangle d.name}.demand" "goal" (goal ++ [.app "Hom" [l, fm, b], .app "Hom" [r, fm, b]])
          (gens.map fun g => .app "Ask" [after g l, after g r]),
        ruleCmd s!"%uniq.{mangle d.name}" "goal" (goal ++ [.app "Hom" [l, fm, b], .app "Hom" [r, fm, b]] ++ gens.map fun g => E.eq (after g l) (after g r))
          [.union l r],
        -- the self test: a goal into the data type at the root of the statement, or a leg or an
        -- uncurried component of it, asked after the fold of the free model into itself
        ruleCmd s!"%self.{mangle d.name}.demand" "goal" [.app "Root" [l, r], .app "Goal" [l, r], .ty l (.var "a") tE]
          [.app "Ask" [after l (.app (foldMName d.name) [free]), after r (.app (foldMName d.name) [free])]],
        ruleCmd s!"%self.{mangle d.name}" "goal" [.app "Root" [l, r], .app "Goal" [l, r], .ty l (.var "a") tE,
            .eq (after l (.app (foldMName d.name) [free])) (after r (.app (foldMName d.name) [free]))]
          [.union l r],
        ruleCmd s!"%uniq.{mangle d.name}.earn.r" "goal" (goal ++ [.app "Hom" [l, fm, b]]) [.app "HomAsk" [r, fm, b]],
        ruleCmd s!"%uniq.{mangle d.name}.earn.l" "goal" (goal ++ [.app "Hom" [r, fm, b]]) [.app "HomAsk" [l, fm, b]]])
where
  obCmdFor (d : FData) : String := constructorCmd ("T." ++ mangle d.name) (d.params.map fun _ => "Ob") "Ob"

/-- What a model between sketches gives: its reduct, a constructor of models; once admitted, the
reduct of a model of its target written out at the model's images, lawful when the model is, and
a homomorphism of models one of their reducts when it sends the carrier to the carrier and each
parameter to a parameter. -/
def Checked.reductCmds (c : Checked) (m : Morphism) (admitted : Bool) : Except String (List String) := do
  let ctor := constructorCmd (reductName m.name) ["Model"] "Model"
  if !admitted then return [ctor]
  let some tsk := c.sketch? m.tgt
    | throw s!"no sketch {m.tgt}"
  let some ssk := c.sketch? m.src
    | throw s!"no sketch {m.src}"
  let sc := Scope.schematic c tsk
  let k ← tsk.modelPat c ""
  let (km, rm) := (E.var "K__", E.var "R__")
  let red (x : E) := E.app (reductName m.name) [x]
  let obs ← m.obs.mapM fun (_, a) => obE sc a
  let ars ← m.ars.mapM fun (_, f) => E.norm <$> base sc f
  let written := [E.eq km k.term, .eq rm (red km)] ++ k.typing
  let sortsToSorts := match ssk.carrierIx, tsk.carrierIx with
    | (some cs, ps), (some ct, pt) =>
      (m.obs.getD cs ("", .unit)).2.beq (.sym (tsk.obs.getD ct ""))
        && ps.all fun i => match (m.obs.getD i ("", .unit)).2 with
          | .sym o => pt.any (tsk.obs.getD · "" == o)
          | _ => false
    | _, _ => false
  let homs ← if !sortsToSorts then pure [] else do
    let carrier := (tsk.carrierIx.1.map (tsk.obs.getD · "")).getD ""
    let a ← tsk.modelPat c "a" (· != carrier)
    let b ← tsk.modelPat c "b" (· != carrier)
    let (am, bm, h) := (E.var "A__", E.var "B__", E.var "h")
    pure [ruleCmd s!"%homred.{mangle m.name}" "typing"
      ([E.eq am a.term, .eq bm b.term] ++ a.typing ++ b.typing
        ++ [.app "Hom" [h, am, bm], .eq (.var "RA__") (red am), .eq (.var "RB__") (red bm)])
      [.app "Hom" [h, .var "RA__", .var "RB__"]]]
  pure ([ctor,
    ruleCmd s!"%red.{mangle m.name}" "typing" written [.union rm (.app (modelName m.src) (obs ++ ars))],
    ruleCmd s!"%red.{mangle m.name}.lawful" "typing" (written ++ [.app "Lawful" [km]]) [.app "Lawful" [rm]]] ++ homs)

/-- A law or a theorem of a sketch whose laws are rules at its lawful models: from left to right
(both ways if asked) at every model matched whole that is lawful, the sketch's symbols bound by the
match. -/
def lawAtModels (c : Checked) (sigs : List (String × Sig)) (sk : Sketch) (l : Law) (mode : RuleMode) :
    Except String (List String) := do
  let sc := Scope.schematic c sk
  let name := s!"{mangle sk.name}.{mangle l.name}"
  let (src, lhs, rhs) ← sidesE sigs sc l.src l.tgt l.lhs l.rhs
  let tgtE ← obE sc l.tgt
  let k ← sk.modelPat c ""
  let model := [E.eq (.var "M__") k.term, .app "Lawful" [.var "M__"]] ++ k.typing
  let rule (name : String) (lhs rhs : E) := (equationRule name src tgtE lhs rhs (model := model)).toList
  pure (match mode with
    | .norule => []
    | .forward => rule name lhs rhs
    | .both => rule name lhs rhs ++ rule (name ++ "-rev") rhs lhs)

/-- An arrow into a free model, `(at (T A …) φ)`, and what it owes: for φ an expression of T's
sketch from an object of its parameters into the sort T defines, its square along every fold,
`(seq (at (T x …) φ) (fold T id)) = φ` over the sketch. -/
def Checked.specOf (c : Checked) (d : Def) : Option (Sketch × FData × MForm Ty × Tm Ty × Owed) := do
  let .atM k@(.free t _) f phi _ _ := d.body | none
  let fd ← c.fdatas.find? (·.name == t)
  let fr ← c.sketch? f
  guard (phi.tgt.beq (.sym fd.sort) && !phi.src.holds fun | .sym o => o == fd.sort | _ => false)
  let generic : MForm Ty := .free t (fd.params.map fun x => .sym (((fd.binds.find? (·.2 == x)).map (·.1)).getD ""))
  let (_, kobs) ← (c.formObs generic).toOption
  let mid := phi.tgt.subst kobs
  let lhs := Tm.seq (.atM generic f phi phi.src mid) (.foldM t (.generic f) mid phi.tgt)
  let law : Law := { name := "spec", src := phi.src, tgt := phi.tgt, lhs, rhs := phi }
  pure (fr, fd, k, phi, ⟨"its specification", law, default⟩)

/-- The specification of an arrow into a free model, proved, as a rule: the arrow at an instance,
then the fold into any lawful model at the instance's objects, is φ at that model. The model's
symbols are pattern variables apart from the definition's own sketch's. -/
def Checked.specRule (c : Checked) (sk : Sketch) (d : Def) : Except String (List String) := do
  let some (fr, fd, .free _ inst, phi, _) := c.specOf d
    | pure []
  let k ← fr.modelPat c "K" (fun _ => false)
  let ix (o : Name) := (fr.obs.findIdx? (· == o)).getD 0
  let own := Scope.schematic c sk
  -- the definition's variables, from the parameters of the model folded into; a parameter given
  -- an object of no variable is that object in the model matched
  let mut pairs : List (Name × E) := []
  let mut fixed : List (String × E) := []
  for (y, a) in fd.params.zip inst do
    let p := ((fd.binds.find? (·.2 == y)).map (·.1)).getD ""
    match a with
    | .var x => pairs := pairs ++ [(x, k.obs.getD (ix p) .one)]
    | a =>
      if a.hasVar then throw s!"the specification of {d.name} is a rule only at a free model at its object variables or at closed objects, not at {a.show}"
      fixed := fixed ++ [(schematicOb p ++ "K", ← obE own a)]
  let k : MPat := ⟨k.term.subst fixed, k.obs.map (·.subst fixed), k.ars, k.typing.map (·.subst fixed)⟩
  let args ← d.vars.mapM fun x => match pairs.lookup x with
    | some e => pure e
    | none => throw s!"the object variable {x} of {d.name} is not a parameter of the free model"
  let dE := E.app (defName sk.name d.name) (args ++ (← own.symbolsOf sk).map (·.1))
  let ownTyping ← sk.ars.mapM fun (s, a, b) => do pure (E.ty (.var (schematicAr s)) (← obE own a) (← obE own b))
  let σ := (fr.obs.map schematicOb).zip k.obs ++ (fr.ars.map (schematicAr ·.1)).zip k.ars
  let rhs := (← base (Scope.schematic c fr) phi).norm.subst σ
  -- the definition's source at the instance
  let tE := (← obE own d.src).subst ((d.vars.map schematicVar).zip args)
  let (km, v, t) := (E.var "K__", E.var "v", E.var "t__")
  pure [ruleCmd s!"%spec-{defName sk.name d.name}" "lemmas"
    ([E.eq km k.term, .app "Lawful" [km]] ++ k.typing ++ ownTyping
      ++ [.eq t (.ap (.app (foldMName fd.name) [km]) (.ap dE v)), .ty v (.var "g") tE])
    [.union t (.ap rhs v)]]

/-- A definition that is a fold out of a free model, or an expression at a model, is that arrow:
its constant and its body are one, so that what holds of a fold (a homomorphism) holds of it. -/
def Checked.defArrowCmds (c : Checked) (sk : Sketch) (d : Def) : Except String (List String) := do
  unless d.body matches .foldM .. | .atM .. do return []
  if !d.ctx.isUnit || c.lawDependent sk d then return []
  let sc := Scope.schematic c sk
  let obs := d.vars.map schematicVar ++ sk.obs.map schematicOb
  let ars := sk.ars.map fun (s, _) => schematicAr s
  -- a definition into an exponential is declared uncurried, and so is its body here
  let body ← match d.tgt with
    | .exp .. => unc sc d.body
    | _ => base sc d.body
  pure [rewriteCmd s!"%arrow-{defName sk.name d.name}" (.app (defName sk.name d.name) ((obs ++ ars).map .var)) body.norm]

/-- The generic model of the sketch, lawful in the theory of what is stated over it. -/
def Checked.genericLawful (c : Checked) (sk : Sketch) : Except String String := do
  let sc := Scope.constants c sk true
  pure (E.app "Lawful" [.app (modelName sk.name) ((← sc.symbolsOf sk).map (·.1))]).show

end Lawvere.Lang
