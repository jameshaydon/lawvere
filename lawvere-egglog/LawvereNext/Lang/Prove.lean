import LawvereNext.Lang.Structure

/-!
# The prover's driver

The theorems of a checked file are taken in the order they were stated. Each is first run on
samples, when its sketch is hosted: a sample at which the two sides differ refutes it, and the
prover is not asked. Otherwise the theory of everything declared before it is emitted, with the
rule of each earlier theorem that was proved, and egglog is run on it under a limit of time and
of memory. A theorem that is proved gives its rule to those after it; one that is admitted
does too, and every verdict that needed it says so. A failure to prove is never a refutation.
-/

namespace Lawvere.Lang

/-- The limits of one run of egglog: seconds, and kilobytes of address space. -/
def timeLimit : Nat := 120
def memoryLimit : Nat := 16000000

/-- The seconds and the kilobytes allowed to a run that only asks what a failure rests on: its
rules include statements that were not proved, which may be false, and a false rule can make
the search grow without end. -/
def probeLimit : Nat := 10
def probeMemoryLimit : Nat := 4000000

inductive Verdict where
  /-- Proved, at the round reached; `how` says by what induction or chain. -/
  | proved (round ms : Nat) (how : String := "")
  /-- Not proved: why the search ended, and what induction was tried. -/
  | notProved (why : String) (ms : Nat) (tried : String := "")
  | refuted (sample left right : Value)
  | admitted
  /-- The run did not give a verdict: a fault of the emitter or of the installation. -/
  | failed (why : String)

def Verdict.isProved : Verdict → Bool
  | .proved .. => true
  | _ => false

def Verdict.show : Verdict → String
  | .proved round ms how => s!"proved (round {round}{how}, {ms} ms)"
  | .notProved why ms tried => s!"not proved ({why}{tried}, {ms} ms)"
  | .refuted v l r => s!"refuted by a sample: at {v.show}, left {l.show}, right {r.show}"
  | .admitted => "admitted, not proved"
  | .failed why => s!"no verdict: {why}"

/-- A declaration that has a place in the order of the file, with its sketch. -/
inductive Placed where
  | pdata (d : PData)
  | data (d : Data)
  | defn (d : Def)
  | law (l : Law)
  | theorem (t : Theorem)
  | fdata (d : FData)
  /-- A model between sketches, which owes its source's laws. -/
  | model (m : Morphism)

def Placed.seq : Placed → Nat
  | .fdata d => d.seq
  | .model m => m.seq
  | .pdata d => d.seq
  | .data d => d.seq
  | .defn d => d.seq
  | .law l => l.seq
  | .theorem t => t.seq

/-- The placed declarations of the file, in order. -/
def Checked.placed (c : Checked) : List (Sketch × Placed) :=
  let all := c.sketches.flatMap fun sk =>
    (sk.datas.map Placed.data ++ sk.defs.map Placed.defn ++ sk.laws.map Placed.law ++ sk.theorems.map Placed.theorem).map ((sk, ·))
  let datas := c.datas.map fun d => (({ name := "" } : Sketch), Placed.pdata d)
  let fdatas := c.fdatas.map fun d => (({ name := "" } : Sketch), Placed.fdata d)
  let models := (c.morphisms.filter (·.written.isSome)).filterMap fun m => (c.sketch? m.tgt).map ((·, Placed.model m))
  ((datas ++ fdatas ++ models ++ all).toArray.qsort fun x y => x.2.seq < y.2.seq).toList

/-- A definition among `uses` placed after `seq` that owes something or reaches one that does: only a
symbol's type, declared later in the sketch, can reach one, and it is not yet admitted. (One that owes
nothing adds nothing to a goal it is in.) -/
def Checked.declaredAfter (c : Checked) (seq : Nat) (uses : List (Name × Name)) : Option (Name × Name) :=
  uses.find? fun (h, e) => (c.defn? h e).any fun (_, d) =>
    d.seq > seq && (!d.body.owed.isEmpty || (c.owingUse [⟨h, .defn d⟩] (some (h, e))).isSome)

/-- A theorem by its sketch and its name. -/
abbrev Ref := Name × Name

def showRef (r : Ref) : String := if r.1.isEmpty then r.2 else s!"{r.1}.{r.2}"

/-- The commands of a declaration, or the reason it has none, as a comment. -/
def orComment (what : String) (fallback : List String) : Except String (List String) → List String
  | .ok cmds => cmds
  | .error why => fallback ++ [s!"; not emitted: {what}: {why}"]

/-- The guard facts of the cones of a declaration of the sketch: over a free sketch rules at every
model; over one with laws or a host ground facts, only in its own theory (`home`). -/
def Checked.guards (c : Checked) (sigs : List (String × Sig)) (sk : Sketch) (home : Name) (cones : List (Tm Ty)) :
    Except String (List String) :=
  if cones.isEmpty then pure []
  else if sk.isFree then cones.mapM (guardCmd sigs (Scope.schematic c sk))
  else if sk.name == home then cones.mapM (guardCmd sigs (Scope.constants c sk false))
  else pure []

/-- A law of the sketch is in the theory of `home` with the definitions `defs`: the laws of a sketch
with laws or a host hold of its own symbols, so they are the theory only of what is stated over it,
and one that uses a definition not admitted is not stated. -/
def Law.stated (l : Law) (sk : Sketch) (home : Name) (defs : List Ref) : Bool :=
  sk.name == home && (Site.defRefs [⟨sk.name, .tm l.lhs⟩, ⟨sk.name, .tm l.rhs⟩]).all defs.contains

/-- The laws of the sketch `home`, if it is hosted, that are rules in its theory before the place
`before` with the definitions `defs`: what a verdict there trusts of the host, which only samples
tested. Every such rule counts, used or not. -/
def Checked.hostedLaws (c : Checked) (home : Name) (before : Nat) (defs : List Ref) : List Ref :=
  match c.sketch? home with
  | some sk =>
    if sk.host.isNone then [] else
    (sk.laws.filter fun l => l.seq < before && l.stated sk home defs
      && ((lawCmds c c.sigs sk l .forward).toOption.getD [] |> typedLines c.sigs).any (!·.startsWith ";")).map
      fun l => (sk.name, l.name)
  | none => []

/-- The theory of what is declared before the place 'before': the prelude, the recipe of every
shape of diagram, the symbols of every sketch (an extension's inherited ones are its base's), then
each declaration in order by the recipe; of the theorems, those in 'usable'; of the definitions,
those in 'defs' (the others are not admitted, and nothing that uses one is emitted). Every rule is
typed, the prelude's too. -/
def Checked.theory (c : Checked) (home : Name) (before : Nat) (usable : List Ref) (defs : List Ref)
    (models : List Name := []) (specs : List Ref := []) : List String :=
  let sigs := c.sigs
  let shapes := c.shapes
  let shapeCmds := shapes.flatMap DShape.cmds ++ (if shapes.contains splitShape then splitCmds else [])
  let symbols := c.sketches.flatMap fun sk =>
    let sc := Scope.constants c sk true
    let (iObs, _, iArs) := sk.inherited
    (sk.obs.drop iObs).map (fun o => constructorCmd (obName sk.name o) [] "Ob")
      ++ (sk.ars.drop iArs).flatMap fun (s, a, b) =>
        orComment s!"the arrow symbol {s} of {sk.name}" [constructorCmd (symName sk.name s) []] do
          pure (arrowCmds (symName sk.name s) [] [] (← obE sc a) (← obE sc b))
  let declared := (c.placed.filter (·.2.seq < before)).flatMap fun (sk, p) =>
    match p with
    | .pdata d => orComment s!"the data type {d.name}" [] (EData.cmds <$> pdataE c d)
    | .data d => orComment s!"the data type {d.name} of {sk.name}" [] (do let d ← dataE c sk d; pure (d.obCmd :: d.cmds))
    | .defn d =>
      if !defs.contains (sk.name, d.name) then [] else
      -- what such a definition owes was proved from its sketch's laws: elsewhere it is only its
      -- constructor, with no type and no unfolding, as its guards are
      if c.lawDependent sk d && sk.name != home then [] else
      orComment s!"the definition {d.name} of {sk.name}"
        [constructorCmd (defName sk.name d.name) (d.vars.map (fun _ => "Ob") ++ sk.obs.map (fun _ => "Ob") ++ sk.ars.map fun _ => "Arr")]
        (do
          let arrow ← if c.structural then c.defArrowCmds sk d else pure []
          -- the specification as a rule, when it can be one: the definition stands without it
          let spec := if !specs.contains (sk.name, d.name) then [] else
            match c.specRule sk d with
            | .ok rs => rs
            | .error why => [s!"; not emitted: the specification of {d.name} as a rule: {why}"]
          pure ((← defCmds c sigs sk d) ++ (← c.guards sigs sk home d.body.cones) ++ arrow ++ spec))
    | .fdata d => orComment s!"the data type {d.name}" [] (c.fdataCmds d)
    | .model m => orComment s!"the model {m.name}" [] (c.reductCmds m (models.contains m.name))
    -- a law of a sketch whose laws hold at its lawful models: at every one, in every theory
    | .law l =>
      if c.lawful sk then orComment s!"the law {l.name} of {sk.name}" [] (lawAtModels c sigs sk l .forward)
      else if l.stated sk home defs then orComment s!"the law {l.name} of {sk.name}" [] (lawCmds c sigs sk l .forward)
      else []
    | .theorem t =>
      if usable.contains (sk.name, t.law.name) && c.lawful sk then
        orComment s!"the theorem {t.law.name} of {sk.name}" [] (lawAtModels c sigs sk t.law t.mode)
      else if usable.contains (sk.name, t.law.name) && (sk.isFree || sk.name == home) then
        orComment s!"the theorem {t.law.name} of {sk.name}" []
          (do pure ((← lawCmds c sigs sk t.law t.mode) ++ (← c.guards sigs sk home (t.steps.flatMap Tm.cones))))
      else []
  -- Every data type's object, since the symbols of every sketch are declared.
  let objects := c.datas.filterMap (fun d => (pdataE c d).toOption.map EData.obCmd)
    ++ c.fdatas.map fun d => constructorCmd ("T." ++ mangle d.name) (d.params.map fun _ => "Ob") "Ob"
  -- Models as terms, in a file with data types free on sketches: each sketch's models; the generic
  -- model of a sketch with laws lawful in the theory of what is stated over it.
  let structural := if !c.structural then [] else
    (c.sketches.filter (·.host.isNone)).flatMap (fun sk => orComment s!"the models of {sk.name}" [] (c.modelCmds sk))
      ++ ((c.sketch? home).filter c.lawful).toList.flatMap fun sk => orComment s!"the generic model of {sk.name}" [] ((fun l => [l]) <$> c.genericLawful sk)
  -- Every constructor is declared first: an object's diagram may have as an edge a definition or a
  -- constructor declared after a symbol of that object, and declaring one adds no rule. Those of
  -- the definitions not admitted too, so that what mentions one is still read.
  let allDefs := c.sketches.flatMap fun sk => sk.defs.map fun d =>
    constructorCmd (defName sk.name d.name) (d.vars.map (fun _ => "Ob") ++ sk.obs.map (fun _ => "Ob") ++ sk.ars.map fun _ => "Arr")
  let isCtor (l : String) := l.startsWith "(constructor "
  let rest := symbols ++ structural ++ declared
  let ctors := (objects ++ (rest.filter isCtor) ++ allDefs).eraseDups
  typedLines sigs (topForms prelude ++ (if c.structural then structPrelude else []) ++ shapeCmds ++ ctors ++ rest.filter (!isCtor ·))

/-- A value of an exponential applied to an argument. -/
def Value.apply (c : Checked) : Value → Value → Except String Value
  | .closure r g e a, x => eval c r g e (.pair a x)
  | f, _ => throw s!"{f.show} is not a closure"

/-- The first sample of the source at which the two arrows differ, where both run: on a hosted
sketch, and over data types alone, an object variable sampled at the integers. Into an
exponential they are compared applied, at samples of its argument too. -/
def refutation (c : Checked) (sk : Sketch) (src tgt : Ty) (l r : Tm Ty) : Option Verdict :=
  let ev (f : Tm Ty) (v : Value) := eval c (.host sk.name) f .unit v
  -- Two representatives of a colimit with edges that differ may be equal there: no refutation.
  if c.holdsQuotient sk tgt || !c.sampleable sk then none else
  match tgt with
  | .exp p _ =>
    (samples c sk 3 6 (Ty.pair src p)).findSome? fun v =>
      match v with
      | .record [("1", a), ("2", x)] =>
        match (do (← ev l a).apply c x), (do (← ev r a).apply c x) with
        | .ok y, .ok z => if y.hasClosure || z.hasClosure || y.beq z then none else some (.refuted v y z)
        | _, _ => none
      | _ => none
  | _ =>
    (samples c sk 3 6 src).findSome? fun v =>
      match ev l v, ev r v with
      | .ok x, .ok y => if x.hasClosure || y.hasClosure || x.beq y then none else some (.refuted v x y)
      | _, _ => none

/-- Where egglog is: the variable LAWVERE_EGGLOG, or .tools/egglog/bin/egglog in the working
directory or one above it. -/
def findEgglog : IO (Option String) := do
  if let some path ← IO.getEnv "LAWVERE_EGGLOG" then
    return some path
  let rec search (dir : System.FilePath) (fuel : Nat) : IO (Option String) := do
    let candidate := dir / ".tools" / "egglog" / "bin" / "egglog"
    if ← candidate.pathExists then return some candidate.toString
    match fuel, dir.parent with
    | fuel + 1, some up => search up fuel
    | _, _ => return none
  search (← IO.currentDir) 32

/-- The numerals printed alone on a line, and the tables printed whole, in order. -/
def readOutput (out : String) : List Nat × List String :=
  let nums := (out.splitOn "\n").filterMap fun l => if !l.isEmpty && l.all Char.isDigit then some l.toNat! else none
  let tables := (out.splitOn "((").drop 1
  (nums, tables)

/-- The first n characters, on one line. -/
def clip (n : Nat) (s : String) : String :=
  String.ofList ((s.toList.take n).map fun c => if c == '\n' then ' ' else c)

/-- How egglog is run: where it is, the directory the theories are written in and whether they
are kept there, and the limits of one run in seconds and kilobytes of address space; and what is
done with each verdict line the moment it is decided. -/
structure Runner where
  egglog : String
  dir : System.FilePath
  keep : Bool
  time : Nat := timeLimit
  memory : Nat := memoryLimit
  tell : String → IO Unit := fun _ => pure ()

abbrev ProveM := ReaderT Runner IO

/-- One run of egglog on a file, under the limits, read as a verdict. The program is given on
egglog's standard input, so that each round's line of progress is printed as it ends; a run
stopped at a limit says after which round, and in which file when the files are kept. -/
def runEgglog (file : System.FilePath) : ProveM Verdict := do
  let run ← read
  let start ← IO.monoMsNow
  let out ← IO.Process.output {
    cmd := "bash"
    args := #["-c", s!"ulimit -v {run.memory}; exec timeout -k 2 {run.time} \"$0\" < \"$1\"", run.egglog, file.toString] }
  let ms := (← IO.monoMsNow) - start
  let (nums, tables) := readOutput out.stdout
  let (progress, reading) := nums.splitAt rounds
  let stopped := (if progress.isEmpty then "in round 1" else s!"after round {progress.length}")
    ++ if run.keep then s!", in {file}" else ""
  let says (s : String) := (out.stderr.splitOn s).length > 1
  -- Read from its standard input, egglog goes on after a command that fails, and only says so.
  if says "[ERROR]" then
    return .failed s!"egglog: {clip 400 out.stderr}"
  if out.exitCode == 124 || out.exitCode == 137 then
    return .notProved s!"the time limit of {run.time} s was reached {stopped}" ms
  if says "memory allocation" then
    return .notProved s!"the memory limit of {run.memory} kB was reached {stopped}" ms
  if out.exitCode != 0 then
    return .failed s!"egglog: {clip 400 out.stderr}"
  match reading, tables with
  | tick :: proved :: _, [before, after] =>
    if proved > 0 then return .proved tick ms
    else if before == after then return .notProved "the search saturated" ms
    else return .notProved s!"the bound of {rounds} rounds was reached" ms
  | _, _ => return .failed s!"egglog's output was not understood: {clip 200 out.stdout}"

def Verdict.ms : Verdict → Nat
  | .proved _ ms _ | .notProved _ ms _ => ms
  | _ => 0

def Verdict.round : Verdict → Nat
  | .proved r .. => r
  | _ => 0

/-- What a step that was not proved says about itself, briefly. -/
def Verdict.brief : Verdict → String
  | .proved r .. => s!"round {r}"
  | .notProved why .. => s!"not proved, {why}"
  | v => v.show

/-- A path into a record, as projections; the empty path is the source itself. -/
def showPath : List Name → String
  | [] => "the source"
  | p => String.join (p.map ("." ++ ·))

/-- Prove l = r, of the theorem's type: directly; else by induction on each component of its
source (uncurried, into an exponential) that is of a data type, in order, one egglog file per
constructor. -/
def proveEquation (c : Checked) (sk : Sketch) (law : Law) (l r : Tm Ty) (theory : List String)
    (tag : String) : ProveM Verdict := do
  let dir := (← read).dir
  let sc := Scope.constants c sk true
  let sigs := c.sigs
  match sidesE sigs sc law.src law.tgt l r with
  | .error why => pure (.failed s!"not emitted: {why}")
  | .ok (_, lE, rE) =>
    let setup := varCmds law
    let file := dir / s!"{tag}.egg"
    -- one declaration may come twice (a cone's guard, in two definitions holding it)
    IO.FS.writeFile file ("\n".intercalate (theory.eraseDups ++ goalCmds setup lE rE c.structural) ++ "\n")
    let direct ← runEgglog file
    let .notProved why ms _ := direct
      | return direct
    let srcTy := match law.tgt with
      | .exp p _ => if c.structural then law.src else Ty.pair law.src p
      | _ => law.src
    let mut total := ms
    let mut tried : List String := []
    let mut k := 0
    for (path, a) in srcTy.leaves do
      let some found := dataAt sc a
        | continue
      k := k + 1
      let tgtE := match law.tgt with
        | .exp _ b => if c.structural then obE sc law.tgt else obE sc b
        | t => obE sc t
      match found >>= fun (d, pars) => do inductionSteps sc "s" srcTy (← tgtE) path lE rE d pars with
      | .error e => tried := tried ++ [s!"induction on {showPath path}: not emitted, {e}"]
      | .ok steps =>
        let mut done : List (Name × Nat) := []
        let mut failed : Option (Name × Verdict) := none
        for st in steps do
          if let .error e := do checkType (sigs ++ st.sigs) [] st.lhs st.src (← (E.typeIn sigs [] lE)).2; checkType (sigs ++ st.sigs) [] st.rhs st.src (← (E.typeIn sigs [] rE)).2 then
            failed := some (st.ctor, .failed e); break
          let stepFile := dir / s!"{tag}.ind{k}.{mangle st.ctor}.egg"
          IO.FS.writeFile stepFile ("\n".intercalate (theory.eraseDups ++ goalCmds (setup ++ typedLines (sigs ++ st.sigs) st.setup) st.lhs st.rhs c.structural) ++ "\n")
          let v ← runEgglog stepFile
          total := total + v.ms
          match v with
          | .proved r .. => done := done ++ [(st.ctor, r)]
          | v => failed := some (st.ctor, v); break
        match failed with
        | none =>
          let rounds := done.map (·.2)
          return .proved (rounds.foldl max 0) total
            s!", by induction on {showPath path}: {", ".intercalate (done.map fun (k, r) => s!"{k} round {r}")}"
        | some (ctor, v) => tried := tried ++ [s!"induction on {showPath path}: {ctor} {v.brief}"]
    pure (.notProved why total (String.join (tried.map ("; " ++ ·))))

/-- Prove a theorem: each step of its chain, two sides being one step. -/
def proveTheorem (c : Checked) (sk : Sketch) (t : Theorem) (theory : List String) (tag : String) :
    ProveM Verdict := do
  let pairs := t.steps.zip (t.steps.drop 1)
  if let [(l, r)] := pairs then
    return ← proveEquation c sk t.law l r theory tag
  let mut results : List Verdict := []
  for ((l, r), i) in pairs.zipIdx do
    let v ← proveEquation c sk t.law l r theory s!"{tag}.step{i + 1}"
    results := results ++ [v]
    unless v.isProved do break
  let ms := (results.map Verdict.ms).foldl (· + ·) 0
  let each := (results.zipIdx.map fun (v, i) => match v with
    | .proved r _ how => s!"{i + 1} round {r}{how}"
    | v => s!"{i + 1} {v.brief}")
  if results.all Verdict.isProved then
    pure (.proved ((results.map Verdict.round).foldl max 0) ms s!", chain of {pairs.length} steps: {"; ".intercalate each}")
  else match results.getLast? with
    | some (.failed why) => pure (.failed why)
    | _ => pure (.notProved s!"step {results.length} of {pairs.length} not proved" ms s!": {"; ".intercalate each}")

/-- The state of the interleaving: the theorems proved; those admitted, and those proved with
an admitted one; those not proved, the refuted left out; and the definitions usable from what is
proved, those usable only with what is admitted, and those not admitted. -/
structure Progress where
  proved : List Ref := []
  admitted : List Ref := []
  /-- Proved with an admitted theorem: used only where the admitted ones are. -/
  resting : List Ref := []
  open_ : List Ref := []
  defsOk : List Ref := []
  defsResting : List Ref := []
  defsBad : List Ref := []
  /-- The models between sketches whose laws are proved, and those not. -/
  modelsOk : List Name := []
  modelsBad : List Name := []
  /-- The arrows into free models whose specifications are proved: rules. -/
  specs : List Ref := []
  /-- Models admitted, and specifications proved, only with what is admitted: used only where it is. -/
  modelsResting : List Name := []
  specsResting : List Ref := []
  /-- Every theorem and definition accepted by `(admit n)`, in order: what a verdict that rests on
  an admission lists. -/
  roots : List Ref := []
  lines : List String := []

/-- The progress with a verdict line added, given to the runner as it is decided: a run stopped
before its end has said what it decided. -/
def Progress.tell (st : Progress) (line : String) : ProveM Progress := do
  (← read).tell line
  pure { st with lines := st.lines ++ [line] }

/-- The equations a declaration owes, posed in order (samples first, then the prover), each with
the guards of the cones of the declaration whose equations are all proved before it: whether all
are proved, and what each gave. -/
def poseOwed (c : Checked) (sk : Sketch) (vars : List Name) (cones : List (Tm Ty)) (owed : List Owed)
    (theory : List String) (tag : String) (sample : Bool) : ProveM (Bool × String × Nat) := do
  let sigs := c.sigs
  let mut said : List String := []
  let mut ms := 0
  for (o, i) in owed.zipIdx do
    let law := { o.law with vars }
    -- the cones whose debts are all before this one (those that owe nothing, at once)
    let pending := (owed.drop i).map (·.cone)
    -- (a cone is ready when neither it nor a cone inside it is still owed)
    let ready := cones.filter fun k => !k.cones.any fun j => pending.any (·.beq j)
    let guards := typedLines sigs ((c.guards sigs sk sk.name ready).toOption.getD [])
    let v ← match (if sample then refutation c sk law.src law.tgt law.lhs law.rhs else none) with
      | some r => pure r
      | none => proveEquation c sk law law.lhs law.rhs (theory ++ guards) s!"{tag}.owed{i + 1}"
    ms := ms + v.ms
    match v with
    | .proved r _ how => said := said ++ [s!"{o.what}: round {r}{how}"]
    | v =>
      said := said ++ [s!"{o.what}: {v.brief}"]
      return (false, "; ".intercalate said, ms)
  pure (true, "; ".intercalate said, ms)

/-- Pose what a declaration owes, from what is proved unless it uses what rests on an admission;
when that does not prove it and something is admitted, again with everything admitted. Whether
all is proved, what each gave, the time, whether that rests on an admission, and, when the theories
are kept, what the retry with everything admitted gave where it failed too. -/
def poseRetrying (c : Checked) (sk : Sketch) (vars : List Name) (cones : List (Tm Ty)) (owed : List Owed)
    (seq : Nat) (tag : String) (sample : Bool) (st : Progress) (resting : Bool) :
    ProveM (Bool × String × Nat × Bool × Option String) := do
  let pose (usable defs : List Ref) (models : List Name) (specs : List Ref) (suffix : String) :=
    poseOwed c sk vars cones owed (c.theory sk.name seq usable defs models specs) s!"{tag}{suffix}" sample
  let (ok, said, ms) ← if !resting then pose st.proved st.defsOk st.modelsOk st.specs "" else pure (false, "", 0)
  if ok || st.roots.isEmpty then return (ok, said, ms, false, none)
  let (ok', said', ms') ← pose (st.proved ++ st.admitted ++ st.resting) (st.defsOk ++ st.defsResting)
    (st.modelsOk ++ st.modelsResting) (st.specs ++ st.specsResting) ".admitted"
  if ok' || said.isEmpty then return (ok', said', ms', ok', none)
  -- (a retry refuted by the same sample is not repeated)
  let sameSample := said' == said && (said.splitOn "refuted by a sample").length > 1
  pure (ok, said, ms, false, if (← read).keep && !sameSample then some s!"{said'}, {ms'} ms" else none)

/-- What a retry with everything admitted that failed gave, before the line's verdict. -/
def retried (what : String) : Option String → String
  | some r => s!"with the admitted, {what} ({r}); "
  | none => ""

/-- What a verdict says of the laws of a hosted sketch that were rules in its theory. -/
def hostedNote (laws : List Ref) : String :=
  if laws.isEmpty then "" else s!"; with the hosted laws {", ".intercalate (laws.map showRef)} (trusted of the host, not proved)"

/-- Prove the theorems of a checked file in order, and admit its definitions that owe something;
one line for each theorem and for each definition that owes or uses what is not admitted. The
emitted theories are written in the runner's directory. Without 'sample' no theorem is run on
samples first: every one is given to the prover, which is how a false statement is shown not to
be proved. -/
def proveAllState (c : Checked) (sample : Bool := true) : ProveM Progress := do
  let mut st : Progress := {}
  let names (refs : List Ref) := ", ".intercalate (refs.map showRef)
  for (sk, p) in c.placed do
    match p with
    | .defn d =>
      let ref : Ref := (sk.name, d.name)
      -- what it uses: its own parts, and the types of its sketch's symbols, which it takes
      let roots := ⟨sk.name, .defn d⟩ :: sk.symbolSites
      let uses := Site.defRefs roots
      -- what it owes is posed in goals holding its sketch's symbols: not before what their types use
      if let some later := if d.body.owed.isEmpty then none else c.declaredAfter d.seq uses then
        st ← { st with defsBad := st.defsBad ++ [ref] }.tell s!"{showRef ref}: not admitted: the type of a symbol of {sk.name} uses {showRef later}, which is not yet admitted"
        continue
      if let some bad := uses.find? st.defsBad.contains then
        st ← { st with defsBad := st.defsBad ++ [ref] }.tell s!"{showRef ref}: not admitted: it uses {showRef bad}, which is not admitted"
        continue
      if let some bad := (Site.models roots).find? st.modelsBad.contains then
        st ← { st with defsBad := st.defsBad ++ [ref] }.tell s!"{showRef ref}: not admitted: it uses {bad}, which is not admitted"
        continue
      if let some (m, h, e) := c.unadmittedAt roots then
        st ← { st with defsBad := st.defsBad ++ [ref] }.tell s!"{showRef ref}: not admitted: it uses {showRef (h, e)} at {m}, whose cone is admitted only where the laws of its sketch hold"
        continue
      let resting := uses.any st.defsResting.contains || (Site.models roots).any st.modelsResting.contains
      let owed := d.body.owed
      -- an arrow into a free model owes its specification, over the free model's sketch
      if let some (fr, _, _, _, spec) := (if owed.isEmpty && !d.admitted then c.specOf d else none) then
        let (ok, said, ms, helped, retry) ← poseRetrying c fr [] [] [spec] d.seq (mangle (showRef ref)) sample st resting
        let resting := resting || helped
        let note := if resting then s!"; with the admitted {names st.roots}" else ""
        st ← (if ok then
            { st with defsOk := if resting then st.defsOk else st.defsOk ++ [ref],
                      defsResting := if resting then st.defsResting ++ [ref] else st.defsResting,
                      specs := if resting then st.specs else st.specs ++ [ref],
                      specsResting := if resting then st.specsResting ++ [ref] else st.specsResting }.tell s!"{showRef ref}: admitted (owes {said}, {ms} ms){note}"
          else { st with defsBad := st.defsBad ++ [ref] }.tell s!"{showRef ref}: {retried "not admitted" retry}not admitted ({said}, {ms} ms)")
        continue
      if owed.isEmpty then
        st := if resting then { st with defsResting := st.defsResting ++ [ref] } else { st with defsOk := st.defsOk ++ [ref] }
      else if d.admitted then
        st ← { st with defsResting := st.defsResting ++ [ref], roots := st.roots ++ [ref] }.tell s!"{showRef ref}: admitted, not proved"
      else
        let (ok, said, ms, helped, retry) ← poseRetrying c sk d.vars d.body.cones owed d.seq (mangle (showRef ref)) sample st resting
        let resting := resting || helped
        let note := (if resting then s!"; with the admitted {names st.roots}" else "")
          ++ hostedNote (c.hostedLaws sk.name d.seq (if helped then st.defsOk ++ st.defsResting else st.defsOk))
        st ← (if ok then
            { st with defsOk := if resting then st.defsOk else st.defsOk ++ [ref],
                      defsResting := if resting then st.defsResting ++ [ref] else st.defsResting }.tell s!"{showRef ref}: admitted (owes {said}, {ms} ms){note}"
          else { st with defsBad := st.defsBad ++ [ref] }.tell s!"{showRef ref}: {retried "not admitted" retry}not admitted ({said}, {ms} ms)")
    | .theorem t =>
      let ref : Ref := (sk.name, t.law.name)
      let roots := t.steps.map (⟨sk.name, .tm ·⟩) ++ [⟨sk.name, .ty t.law.src⟩, ⟨sk.name, .ty t.law.tgt⟩] ++ sk.symbolSites
      let uses := Site.defRefs roots
      if let some later := c.declaredAfter t.seq uses then
        st ← st.tell s!"{showRef ref}: not run: the type of a symbol of {sk.name} uses {showRef later}, which is not yet admitted"
        continue
      if let some bad := uses.find? st.defsBad.contains then
        st ← st.tell s!"{showRef ref}: not run: it uses {showRef bad}, which is not admitted"
        continue
      if let some bad := (Site.models roots).find? st.modelsBad.contains then
        st ← st.tell s!"{showRef ref}: not run: it uses {bad}, which is not admitted"
        continue
      if let some (m, h, e) := c.unadmittedAt roots then
        st ← st.tell s!"{showRef ref}: not run: it uses {showRef (h, e)} at {m}, whose cone is admitted only where the laws of its sketch hold"
        continue
      -- A definition usable only with what is admitted is in its goal: it is run with them.
      let restingDefs := uses.filter st.defsResting.contains
      let mut resting := !restingDefs.isEmpty || (Site.models roots).any st.modelsResting.contains
      let cones := t.steps.flatMap Tm.cones
      -- the models and specifications that rest on an admission are in the theory only with it
      let attempt (usable : List Ref) (defs : List Ref) (tag : String) : ProveM Verdict := do
        let guards := typedLines c.sigs ((c.guards c.sigs sk sk.name cones).toOption.getD [])
        let (models, specs) := if tag.isEmpty then (st.modelsOk, st.specs)
          else (st.modelsOk ++ st.modelsResting, st.specs ++ st.specsResting)
        proveTheorem c sk t (c.theory sk.name t.seq usable defs models specs ++ guards) s!"{mangle (showRef ref)}{tag}"
      -- What its own cones owe comes first, from what is proved, else with what is admitted (and
      -- then the theorem rests on it); without it, its mediating arrows are not in a goal.
      let owed := t.steps.flatMap Tm.owed
      if !owed.isEmpty && !t.admitted then
        let (ok, said, ms, helped, retry) ← poseRetrying c sk t.law.vars cones owed t.seq (mangle (showRef ref)) sample st resting
        unless ok do
          st ← st.tell s!"{showRef ref}: {retried "its cones are not admitted" retry}not run: its cones are not admitted ({said}, {ms} ms)"
          continue
        -- what it owes rests on what is admitted: the theorem does too
        if helped then resting := true
      let refuted : Unit → Option (Nat × Verdict) := fun _ => (t.steps.zip (t.steps.drop 1)).zipIdx.findSome? fun ((l, r), i) =>
        (refutation c sk t.law.src t.law.tgt l r).map ((i, ·))
      -- First from what is proved; then with what is admitted; then, to say what a failure
      -- rests on, with what was stated before and not proved.
      -- with the theories kept, a retry with what is admitted that failed too says what it gave
      let keep := (← read).keep
      let (verdict, note, retry) ← do
        if t.admitted then pure (Verdict.admitted, "", "")
        else if let (true, some (i, v)) := (sample, if sample then refuted () else none) then
          -- A refuted step of a chain says nothing of its two ends.
          if t.steps.length > 2 then pure (.notProved s!"step {i + 1} of {t.steps.length - 1} is {v.show}" 0, "", "")
          else pure (v, "", "")
        else
          let plain ← if !resting then attempt st.proved st.defsOk "" else pure (.notProved "" 0)
          let helped ← if plain.isProved || st.roots.isEmpty then pure plain
            else attempt (st.proved ++ st.admitted ++ st.resting) (st.defsOk ++ st.defsResting) ".admitted"
          let retry := if keep && !resting && !plain.isProved && !st.roots.isEmpty then s!"with the admitted, {helped.show}; " else ""
          if plain.isProved then pure (plain, "", "")
          else if helped.isProved then pure (helped, s!"; with the admitted {names st.roots}", "")
          else if st.open_.isEmpty then pure ((if !resting then plain else helped), "", retry)
          else
            let assumed ← withReader (fun r => { r with time := min r.time probeLimit, memory := min r.memory probeMemoryLimit })
              (attempt (st.proved ++ st.admitted ++ st.resting ++ st.open_) (st.defsOk ++ st.defsResting) ".open")
            let hostedThere := hostedNote (c.hostedLaws sk.name t.seq (st.defsOk ++ st.defsResting))
            pure ((if !resting then plain else helped),
              if assumed.isProved then s!"; it follows with {names st.open_}, not proved{hostedThere}" else "", retry)
      let noRule := match t.mode, lawCmds c c.sigs sk t.law t.mode with
        | .norule, _ => ""
        | _, .ok [] => "; it gives no rule: its right side has a variable its left side does not"
        | .both, .ok [_] =>
          if (lawCmds c c.sigs sk t.law .forward).toOption.getD [] |>.isEmpty then "; it gives no rule from left to right"
          else "; it gives no rule from right to left"
        | _, .error why => s!"; it gives no rule: {why}"
        | _, _ => ""
      let noRule := if verdict.isProved || t.admitted then noRule else ""
      -- What could not be emitted before it is opaque to the prover: said where it may matter.
      let refutedNow := match verdict with | .refuted .. => true | _ => false
      let missing := if verdict.isProved || t.admitted || refutedNow then [] else
        (c.theory sk.name t.seq st.proved st.defsOk st.modelsOk st.specs).filterMap fun l =>
          if l.startsWith "; not emitted: " then some (l.drop "; not emitted: ".length).toString else none
      let noRule := noRule ++ (if missing.isEmpty then "" else s!"; not emitted before it: {"; ".intercalate missing}")
      -- what it trusts of the host: from the theory its verdict was found in
      let hosted := if !verdict.isProved then "" else
        hostedNote (c.hostedLaws sk.name t.seq (if resting || !note.isEmpty then st.defsOk ++ st.defsResting else st.defsOk))
      st ← st.tell s!"{showRef ref}: {retry}{verdict.show}{note}{hosted}{noRule}"
      st := match verdict with
        | .proved .. => if note.isEmpty then { st with proved := st.proved ++ [ref] } else { st with resting := st.resting ++ [ref] }
        | .admitted => { st with admitted := st.admitted ++ [ref], roots := st.roots ++ [ref] }
        | .refuted .. => st
        | _ => { st with open_ := st.open_ ++ [ref] }
    | .model m =>
      -- what it owes: each law of its source, translated, over the generic model of its target
      let owed : List Owed := (c.obligations.filter (·.model == some m.name)).map fun o =>
        ⟨o.law, { name := o.law, src := o.src, tgt := o.tgt, lhs := o.lhs, rhs := o.rhs }, default⟩
      if let some bad := (Site.models (owed.flatMap fun o => [⟨sk.name, .tm o.law.lhs⟩, ⟨sk.name, .tm o.law.rhs⟩])).find? st.modelsBad.contains then
        st ← { st with modelsBad := st.modelsBad ++ [m.name] }.tell s!"{m.name}: not admitted: it uses {bad}, which is not admitted"
        continue
      let sides : List Site := owed.flatMap fun o => [⟨sk.name, .tm o.law.lhs⟩, ⟨sk.name, .tm o.law.rhs⟩]
      if let some bad := (Site.defRefs sides).find? st.defsBad.contains then
        st ← { st with modelsBad := st.modelsBad ++ [m.name] }.tell s!"{m.name}: not admitted: it uses {showRef bad}, which is not admitted"
        continue
      let resting := (Site.defRefs sides).any st.defsResting.contains || (Site.models sides).any st.modelsResting.contains
      let (ok, said, ms, helped, retry) ← poseRetrying c sk [] [] owed m.seq (mangle m.name) sample st resting
      let resting := resting || helped
      let note := if resting then s!"; with the admitted {names st.roots}" else ""
      st ← (if ok then { st with modelsOk := if resting then st.modelsOk else st.modelsOk ++ [m.name],
                                 modelsResting := if resting then st.modelsResting ++ [m.name] else st.modelsResting }.tell s!"{m.name}: admitted (owes {said}, {ms} ms){note}"
        else { st with modelsBad := st.modelsBad ++ [m.name] }.tell s!"{m.name}: {retried "not admitted" retry}not admitted ({said}, {ms} ms)")
    | _ => continue
  pure st

def proveAll (c : Checked) (sample : Bool := true) : ProveM (List String) := do
  pure (← proveAllState c sample).lines

/-- What `lawvere run --using p` runs, given the prover's state after the file: only when the
projection's debt and the square of each realisation it uses are proved, none of them with what is
admitted; otherwise the reason it does not run. -/
def Checked.usingProved (c : Checked) (p : Name) (st : Progress) : Except String (Checked × String) := do
  let c' ← c.using p
  let some (sk, t) := c.sketches.findSome? fun sk => (sk.theorems.find? fun t => t.law.name == p && t.projects.isSome).map ((sk, ·))
    | throw s!"no projection {p}"
  let some (uses, _) := t.projects | throw s!"no projection {p}"
  -- by the declaration, not by its printed name, which two declarations may share
  for n in uses ++ [p] do
    unless st.proved.contains (sk.name, n) do
      throw s!"{showRef (sk.name, n)} is not proved without an admission: lawvere run --using {p} does not run it"
  pure (c', s!"; through {", ".intercalate uses} and the projection {p}, each proved by lawvere prove in this run")

end Lawvere.Lang
