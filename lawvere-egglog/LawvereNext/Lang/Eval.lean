import LawvereNext.Lang.Check

/-!
# The evaluator

A checked arrow expression is run on an untyped value, in the value of its context: an arrow
symbol is its host entry or a constructor, or its image at the model the expression is read at;
a definition is its body, a fold the recursion over a value of the data type, `curry` a closure
and `ev` its application. `run` reads its input as the pair of a context and an argument, `sub`
computes the context of its part, `ask` is the context. The value of a closed arrow is its
result at the empty record.

An obligation is tested by running its two sides on samples enumerated from its source object.
That is testing: a law that holds on the samples is not thereby proved.
-/

namespace Lawvere.Lang

/-- Evaluation stops only on a value that is not of the expression's source type, which
checking excludes; the message is for a fault of the implementation. -/
def stuck {α : Type} (f : String) (v : Value) : Except String α :=
  throw s!"{f} cannot be run at {v.show}"

/-- A value of the object expression `a`, with `h b` applied at each part `b` of `a` where it
is defined: under a record, a variant, and a data type of the file, through its constructors. -/
partial def mapAt (ds : List PData) (h : Ty → Option (Value → Except String Value)) (a : Ty) (v : Value) :
    Except String Value :=
  match h a with
  | some k => k v
  | none =>
    match a, v with
    | .row .record row, .record fields =>
      .record <$> (row.zip fields).mapM fun ((_, b), (l, w)) => do pure (l, ← mapAt ds h b w)
    | .row .variant row, .variant l w =>
      match row.lookup l with
      | some b => .variant l <$> mapAt ds h b w
      | none => stuck a.show v
    | .app t args, .con c w =>
      match (ds.find? (·.name == t)).bind fun d => (d.ctors.lookup c).map (·.inst (d.params.zip args)) with
      | some dom => .con c <$> mapAt ds h dom w
      | none => stuck a.show v
    | _, _ => pure v

/-- The constructors of a data type with their domains, and which objects are the data type
itself there: for a data type of the sketch, and for one of the file. -/
def Data.recursion (d : Data) : List (Name × Ty) × (Ty → Bool) :=
  (d.ctors.map fun (c, dom, _) => (c, dom), fun
    | .sym o => d.defines o
    | _ => false)

def PData.recursion (d : PData) : List (Name × Ty) × (Ty → Bool) :=
  (d.ctors, fun
    | .app t _ => t == d.name
    | _ => false)

/-- The sketch whose names the expression read is in: its data types are its own. -/
def Reading.sketch : Reading → Name
  | .host sk => sk
  | .model src .. => src

/-- The constructor a symbol of the sketch names, of one of its data types. -/
def Sketch.ctorOf (sk : Sketch) (s : Name) : Option Name :=
  sk.datas.findSome? fun d => (d.ctors.find? fun (k, _) => d.symbol k == s).map (·.1)

/-- The reading of a model expression: its sketch's symbols read as the model's images, the free
model's as its constructors. -/
partial def formReading (c : Checked) (r : Reading) : MForm Ty → Except String Reading
  | .generic _ => pure r
  | .free d _ => do
    let some fd := c.fdatas.find? (·.name == d)
      | throw s!"no data type {d} free on a sketch"
    pure (.model fd.free (fd.ctors.map fun (s, a, b) => (s, Tm.con d s a b)) .unit r)
  | .reduct m k => do
    let some mor := c.morphisms.find? (·.name == m)
      | throw s!"no model {m}"
    pure (.model mor.src mor.ars .unit (← formReading c r k))

mutual

/-- The value of `f` at `v`, in the context `ctx`, with the symbols read by `r`; `c` is the file. -/
partial def eval (c : Checked) (r : Reading) (f : Tm Ty) (ctx v : Value) : Except String Value :=
  let run (g : Tm Ty) := eval c r g ctx
  let ds := c.datas
  match f with
  | .id _ => pure v
  | .seq g h => do run h (← run g v)
  | .lit n _ _ => pure (.int n)
  | .con _ k _ _ => pure (.con k v)
  | .sym s _ _ => symbol c r s v
  | .defn home d _ _ _ =>
    match (c.sketch? home).bind fun sk => sk.defs.find? (·.name == d) with
    -- A definition of another sketch is read as at the model of it that moves nothing: its names
    -- are its sketch's, its symbols read as here.
    | some d => eval c (if home == r.sketch then r else .model home [] .unit r) d.body (if d.ctx.isUnit then .unit else ctx) v
    | none => stuck f.show v
  | .proj l _ _ =>
    match v with
    | .record fields => (fields.lookup l).elim (stuck f.show v) pure
    | _ => stuck f.show v
  | .cone _ _ legs => .record <$> legs.mapM fun (l, g) => do pure (l, ← run g v)
  | .inj l _ _ => pure (.variant l v)
  | .case _ _ legs =>
    match v with
    | .variant l w => (legs.lookup l).elim (stuck f.show v) (run · w)
    | _ => stuck f.show v
  | .map t _ _ fs =>
    match ds.find? (·.name == t) with
    | some d =>
      let onParam : Ty → Option (Value → Except String Value)
        | .var x => ((d.params.zip fs).lookup x).map run
        | _ => none
      mapAt ds onParam d.self v
    | none => stuck f.show v
  | .fold o _ _ legs =>
    let sk := (c.sketch? r.sketch).getD { name := "" }
    match (sk.dataOf o).map Data.recursion <|> (ds.find? (·.name == o)).map PData.recursion with
    | some d => foldData c r o d legs ctx v
    | none => stuck f.show v
  | .ask .. => pure ctx
  | .run _ _ g =>
    match v with
    | .record [("1", e), ("2", a)] => eval c r g e a
    | _ => stuck f.show v
  | .sub u g => do eval c r g (← eval c r u .unit ctx) v
  | .wk _ g => eval c r g .unit v
  | .curry _ _ g => pure (.closure r g ctx v)
  | .ev .. =>
    match v with
    | .record [("1", .closure r' g e a), ("2", x)] => eval c r' g e (.pair a x)
    | _ => stuck f.show v
  | .at _ src gam e _ ars _ g _ _ =>
    -- The images are read in the context of the model, the expression in its own.
    let (outer, inner) := match gam.isUnit, e.isUnit, ctx with
      | _, true, _ => (ctx, Value.unit)
      | true, false, _ => (Value.unit, ctx)
      | false, false, .record [("1", x), ("2", y)] => (x, y)
      | false, false, _ => (ctx, ctx)
    eval c (.model src ars outer r) g inner v
  -- A value of a limit is its vertex values by label; of a colimit, a vertex label with a value.
  | .leg .record _ l _ _ =>
    match v with
    | .record fields => (fields.lookup l).elim (stuck f.show v) pure
    | _ => stuck f.show v
  | .leg .variant _ l _ _ => pure (.variant l v)
  | .mediate .record _ _ _ legs _ _ => .record <$> legs.mapM fun (l, g) => do pure (l, ← run g v)
  | .mediate .variant _ _ _ legs _ _ =>
    match v with
    | .variant l w => (legs.lookup l).elim (stuck f.show v) (run · w)
    | _ => stuck f.show v
  | .split g _ _ => do
    match ← eval c r g .unit v with
    | w@(.variant l u) => pure (.variant l (.record [("o", w), ("x", v), ("y", u)]))
    | w => stuck f.show w
  -- A value of a free model with laws is an unnormalised term, which a fold recurses on.
  | .foldM d k _ _ => do
    let some fd := c.fdatas.find? (·.name == d)
      | stuck f.show v
    foldFree c fd (← formReading c r k) v
  | .atM k _ g _ _ => do eval c (← formReading c r k) g .unit v

/-- An arrow symbol as the reading has it: an image of a model, an entry of the host, or a
constructor of a data type of the sketch. -/
partial def symbol (c : Checked) (r : Reading) (s : Name) (v : Value) : Except String Value :=
  match r with
  | .model src images ctx outer =>
    match images.lookup s, (c.sketch? src).bind (·.ctorOf s) with
    | some g, _ => eval c outer g ctx v
    | none, some k => pure (.con k v)
    | none, none => symbol c outer s v
  | .host n =>
    let sk := (c.sketch? n).getD { name := n }
    match (sk.host.bind (·.ars.lookup s)).bind hostEntry? with
    | some entry =>
      match entry.fn v with
      | some w => pure w
      | none => stuck s v
    | none =>
      match sk.ctorOf s with
      | some k => pure (.con k v)
      | none => stuck s v

/-- The fold of a value of a free model, an unnormalised term, into the model the reading reads
the symbols at: at a constructor, the fold of each argument in the data type, then the image. -/
partial def foldFree (c : Checked) (fd : FData) (rd : Reading) (v : Value) : Except String Value :=
  match v with
  | .con s arg =>
    match fd.ctors.lookup s with
    | some (dom, _) => do
      let arg' ← match dom, arg with
        | .row .record fields, .record vs => Value.record <$> vs.mapM fun (l, w) => do
            pure (l, ← if (fields.lookup l).any (·.beq fd.self) then foldFree c fd rd w else pure w)
        | a, w => if a.beq fd.self then foldFree c fd rd w else pure w
      symbol c rd s arg'
    | none => stuck s!"the fold of {fd.name}" v
  | _ => stuck s!"the fold of {fd.name}" v

/-- The fold of a value of the data type: at a constructor, the fold of each argument that is
itself of the data type, then the constructor's leg. -/
partial def foldData (c : Checked) (r : Reading) (name : Name) (d : List (Name × Ty) × (Ty → Bool))
    (legs : List (Name × Tm Ty)) (ctx v : Value) : Except String Value :=
  match v with
  | .con k arg =>
    match d.1.lookup k, legs.lookup k with
    | some dom, some leg => do
      let args ← mapAt c.datas (fun a => if d.2 a then some (foldData c r name d legs ctx) else none) dom arg
      eval c r leg ctx args
    | _, _ => stuck s!"the fold of {name}" v
  | _ => stuck s!"the fold of {name}" v

end

/-- Whether a value of the object may hold a value of a colimit with edges: in its parts, and in
the constructors of the data types in it. Two such values are compared by representatives, which
does not decide their equality. -/
def Checked.holdsQuotient (c : Checked) (sk : Sketch) (a : Ty) : Bool :=
  (Site.universe c (fun v => v == .ob || v == .vertex || v == .named) [⟨sk.name, .ty a⟩]).any fun s =>
    match s.ty? with
    | some (.dia .variant ..) => true
    -- a value of a free model with laws is an unnormalised term, which decides nothing either
    | some (.app t _) => c.fdatas.any (·.name == t)
    | _ => false

/-- Whether a sample of a statement over the sketch decides anything: a value computed without
its symbols is the statement's value at every model, but only if there is a model. One with a host
has its host; one with laws may have none; one with an arrow symbol into an object that may be
empty (a limit with edges, the empty variant, a free model with laws, which has no element when
its sketch has no constant and no generator at an inhabited object) may have none either. -/
partial def Checked.sampleable (c : Checked) (sk : Sketch) : Bool :=
  sk.host.isSome || (sk.laws.isEmpty && sk.ars.all fun (_, _, b) => !mayBeEmpty b && !reachesFree b)
where
  -- a free model with laws in what the values are made of, through the data types they name
  reachesFree (a : Ty) : Bool :=
    (Site.universe c (fun v => v == .ob || v == .vertex || v == .named) [⟨sk.name, .ty a⟩]).any fun s =>
      match s.ty? with
      | some (.app t _) => c.fdatas.any (·.name == t)
      | _ => false
  mayBeEmpty : Ty → Bool
    | .dia .record .. => true
    | .row .variant [] => true
    | .row _ r => r.any (mayBeEmpty ·.2)
    | .app t args => c.fdatas.any (·.name == t) || args.any mayBeEmpty
    | .exp _ b => mayBeEmpty b
    | _ => false

/-! ## Samples -/

/-- At most this many samples of one object, and so of one law. -/
def sampleBound : Nat := 1000

/-- Every way of taking one of each, the last varying fastest; at most `sampleBound`. -/
def combinations {α : Type} : List (List α) → List (List α)
  | [] => [[]]
  | xs :: rest =>
    let tails := combinations rest
    (xs.flatMap fun x => tails.map (x :: ·)).take sampleBound

/-- Samples of an object of a hosted sketch. A host type gives the first `width` of its fixed
samples; a record every combination of its fields' samples; a variant the samples of each
alternative; an object of a data type the terms of depth at most `depth`, with two samples of
each host type inside them. -/
partial def samples (c : Checked) (sk : Sketch) (depth width : Nat) : Ty → List Value
  | .sym o =>
    match sk.host.bind (·.obs.lookup o) with
    | some t => (hostSamples t).take width
    | none =>
      if depth == 0 then []
      else sk.datas.flatMap fun d => d.ctors.flatMap fun (k, dom, cod) =>
        if cod.beq (.sym o) then (samples c sk (depth - 1) 2 dom).map (.con k) else []
  -- An object variable is sampled at the integers: any object would do.
  | .var _ => (hostSamples "Int").take width
  | .app t args =>
    if depth == 0 then []
    else ((c.datas.find? (·.name == t)).map fun d => d.ctors.flatMap fun (k, dom) =>
      (samples c sk (depth - 1) 2 (dom.inst (d.params.zip args))).map (.con k)).getD []
  | .row .record row =>
    (combinations (row.map fun (l, a) => (samples c sk depth width a).map ((l, ·)))).map .record
  | .row .variant row => (row.flatMap fun (l, a) => (samples c sk depth width a).map (.variant l)).take sampleBound
  | .exp .. => []
  -- A limit: the records of its vertices at which every edge holds, where that can be decided.
  | .dia .record _ vs es =>
    if vs.any fun (_, a) => a.hasExp || c.holdsQuotient sk a then []
    else
      let all := combinations (vs.map fun (l, a) => (samples c sk depth width a).map ((l, ·)))
      all.filterMap fun fields =>
        let holds := es.all fun (x, y, e) =>
          match fields.lookup x, fields.lookup y with
          | some u, some w =>
            match eval c (.host sk.name) e .unit u with
            | .ok z => z.beq w
            | .error _ => false
          | _, _ => false
        if holds then some (.record fields) else none
  -- A colimit: a representative at each vertex.
  | .dia .variant _ vs _ => (vs.flatMap fun (l, a) => (samples c sk depth width a).map (.variant l)).take sampleBound

/-! ## Obligations -/

/-- The two sides of an obligation at a sample. -/
def Obligation.sides (o : Obligation) (c : Checked) (v : Value) : Except String (Value × Value) := do
  pure (← eval c (.host o.host) o.lhs .unit v, ← eval c (.host o.host) o.rhs .unit v)

/-- The obligation with the status that testing gives it: the first failing sample, or the
number of samples it holds on. -/
def Obligation.test (c : Checked) (o : Obligation) : Obligation :=
  match c.sketch? o.host with
  | none => o
  | some sk =>
    if c.holdsQuotient sk o.tgt then { o with status := .quotient } else
    let vs := samples c sk 3 6 o.src
    -- Two functions are not compared: a sample whose values hold one decides nothing.
    -- Representatives of a quotient that differ decide nothing either.
    let failure := vs.findSome? fun v =>
      match o.sides c v with
      | .ok (l, r) =>
        if l.hasClosure || r.hasClosure || c.holdsQuotient sk o.tgt || l.beq r then none else some (Status.fails v l r)
      | .error why => some (.stuck v why)
    let compared := vs.filter fun v => match o.sides c v with
      | .ok (l, r) => !(l.hasClosure || r.hasClosure)
      | .error _ => true
    { o with status := failure.getD (.holds compared.length) }

/-! ## Running a file -/

/-- What a value computed through a mediating arrow whose cone owes what is not proved says: it is
no value of its limit until the cone is admitted. -/
def Checked.unadmittedNote (c : Checked) (roots : List Site) : String :=
  match c.owingUse roots with
  | some (h, e) => s!"; it uses {declName h e}, which owes equations: not admitted until lawvere prove admits it"
  | none => ""

def Run.show (c : Checked) : Run → String
  | .value n f =>
    match eval c (.host n) f .unit .unit with
    | .ok v => v.show ++ c.unadmittedNote [⟨n, .tm f⟩]
    | .error why => s!"not evaluated: {why}"
  | .test o f => showTest c o f ++ c.unadmittedNote [⟨o.host, .tm f⟩, ⟨o.host, .tm o.lhs⟩, ⟨o.host, .tm o.rhs⟩]
where
  showTest (c : Checked) (o : Obligation) (f : Tm Ty) : String :=
    let sides := do
      let v ← eval c (.host o.host) f .unit .unit
      pure (v, ← o.sides c v)
    match sides with
    | .ok (v, l, r) =>
      let quotient := match c.sketch? o.host with
        | some sk => c.holdsQuotient sk o.tgt
        | none => false
      let verdict := if l.hasClosure || r.hasClosure then "not compared, functions"
        else if quotient then "not compared, a colimit with edges"
        else if l.beq r then "holds" else "fails"
      s!"{o.subject}, at {v.show}: left {l.show}, right {r.show}: {verdict}"
    | .error why => s!"not evaluated: {why}"

/-- What `lawvere run` prints: the value of each item asked for, then each obligation as tested,
each saying when it is computed through a definition that owes what is not proved. -/
def Checked.results (c : Checked) : List String :=
  let tested := c.obligations.map fun o =>
    (o.test c).show ++ c.unadmittedNote [⟨o.host, .tm o.lhs⟩, ⟨o.host, .tm o.rhs⟩]
  c.runs.map (Run.show c)
    ++ (if tested.isEmpty then [] else "; laws at models, tested on samples: this is testing, not proof" :: tested)

/-- Whether the object is the pattern with objects put for the symbols `syms`, consistently. -/
partial def Ty.matches (syms : List Name) (pat t : Ty) (σ : List (Name × Ty) := []) : Option (List (Name × Ty)) :=
  match pat, t with
  | .sym o, t =>
    if syms.contains o then
      match σ.lookup o with
      | some u => if u.beq t then some σ else none
      | none => some ((o, t) :: σ)
    else if (Ty.sym o).beq t then some σ else none
  | .app f ps, .app g ts =>
    if f == g && ps.length == ts.length then (ps.zip ts).foldlM (fun σ (p, u) => Ty.matches syms p u σ) σ else none
  | .row k ps, .row k' ts =>
    if k == k' && ps.map (·.1) == ts.map (·.1) then (ps.zip ts).foldlM (fun σ ((_, p), (_, u)) => Ty.matches syms p u σ) σ else none
  | .exp a b, .exp c d => (Ty.matches syms a c σ).bind (Ty.matches syms b d ·)
  | p, t => if p.beq t then some σ else none

/-- The term with each definition `σ` has a replacement for, at its instance, replaced, through its
sub-expressions. -/
partial def Tm.replaceDefs (σ : Name × Name → List Ty → Option (Tm Ty)) : Tm Ty → Tm Ty
  | t@(.defn h d inst _ _) => (σ (h, d) inst).getD t
  | .seq f g => .seq (f.replaceDefs σ) (g.replaceDefs σ)
  | .cone a b ls => .cone a b (ls.map fun (l, f) => (l, f.replaceDefs σ))
  | .case a b ls => .case a b (ls.map fun (l, f) => (l, f.replaceDefs σ))
  | .wk x f => .wk x (f.replaceDefs σ)
  | .run a b f => .run a b (f.replaceDefs σ)
  | .curry a b f => .curry a b (f.replaceDefs σ)
  | .sub u f => .sub (u.replaceDefs σ) (f.replaceDefs σ)
  | t => t

/-- The file as `lawvere run --using p` runs it: in each value asked for, the meaning of each
realisation the projection `p` uses is executed by its code, on the representation: stored, the
code, read back. A realisation whose readings are not the projection's is refused. -/
def Checked.using (c : Checked) (p : Name) : Except String Checked := do
  let found := c.sketches.findSome? fun sk =>
    (sk.theorems.find? (·.law.name == p)).bind fun t => t.projects.map ((sk, ·))
  let some (sk, uses, _, _, read, store) := found
    | throw s!"no projection {p}"
  let pairs ← uses.mapM fun u => do
    let some th := sk.theorems.find? (·.law.name == u)
      | throw s!"no realisation {u}"
    let some [code, meaning, input, output] := th.realises
      | throw s!"{u} is no realisation"
    unless input.beq read && output.beq read do
      throw s!"the readings of {u} are not those of the projection {p}"
    let m := match meaning with
      | .wk _ m => m
      | m => m
    let .defn h d inst _ _ := m
      | throw s!"the meaning of {u} is no definition, which a run could replace"
    unless sk.ars.isEmpty do
      throw s!"{u} is over {sk.name}, which has arrow symbols: its code has no images in a run"
    pure ((h, d), inst, Tm.at "using" sk.name .unit .unit [] [] [] (.seq (.seq store code) read) m.src m.tgt)
  -- A square proved from laws holds where they do, which a run does not know.
  unless sk.laws.isEmpty do
    throw s!"{p} is over {sk.name}, which has laws: its squares rest on them, which a run does not have"
  -- a use of the meaning is replaced only at an instance of the realisation's: its sketch's object
  -- symbols, when it has no host, stand for any object; a hosted sketch's are its own, and match
  -- only in a value over it
  let params := if sk.host.isNone then sk.obs else []
  let at_ (here : Name) (r : Name × Name) (inst : List Ty) : Option (Tm Ty) :=
    pairs.findSome? fun (r', pat, t) =>
      let rigid := pat.any (·.holds fun | .sym o => sk.obs.contains o && !params.contains o | _ => false)
      if r' != r || pat.length != inst.length || (rigid && here != sk.name) then none
      else ((pat.zip inst).foldlM (fun σ (p, u) => Ty.matches params p u σ) []).map fun _ => t
  pure { c with runs := c.runs.map fun
    | .value n f => .value n (f.replaceDefs (at_ n))
    | r => r }

/-- What the tool prints for running a source text. -/
def runSource (src : String) : String :=
  match checkSource src with
  | .ok c => "\n".intercalate c.results
  | .error e => e.show

end Lawvere.Lang
