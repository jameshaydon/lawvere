import LawvereNext.Lang.Schema
import LawvereNext.Lang.Prove
import Lean.Data.Json

/-!
# The formal kernel's driver

The declarations of a checked file of the formal kernel are taken in order. A model between sketches
owes its source's laws at its images, posed at the generic model of its target before the model is in
any theory; admitted, its images are rules for what follows. A theorem between functors owes, for each
arrow symbol of its target's sketch, that the two images are equal, posed before its own equation is in
any theory; proved, its equation is a union of the two functor terms for what follows. A theorem between
arrows is posed at the generic object of its context, each step of its chain; proved, it is a rule at
every object of its context. A definition or a theorem whose typing used a model not admitted, an
equation between functors not proved, or a definition not admitted is not posed, and the line says so.

Each search is one run of egglog under limits of time, memory and rounds. A search that did not prove
its statement says whether it ended: the round after the bound is run whole, and egglog's report of it
(`--save-report`) says whether any of its iterations changed the e-graph; the sizes of its tables do not,
since a union changes no size.
-/

namespace Lawvere.Lang.Formal

open Lawvere.Lang

/-- The rounds of a search: every control of the examples settles by round 15. -/
def formalRounds : Nat := 20

structure FRunner where
  egglog : String
  dir : System.FilePath
  keep : Bool
  time : Nat := timeLimit
  memory : Nat := memoryLimit
  rounds : Nat := formalRounds
  tell : String → IO Unit := fun _ => pure ()

abbrev FProveM := ReaderT FRunner IO

/-- Whether the round after the marker changed nothing, by egglog's report of every iteration. -/
def settledByReport (text : String) : Bool :=
  match Lean.Json.parse text with
  | .error _ => false
  | .ok j =>
    match j.getObjVal? "iterations" with
    | .ok (.arr its) =>
      let its := its.toList
      let report (it : Lean.Json) : Lean.Json := (it.getObjVal? "rule_set_report").toOption.getD .null
      let marked (it : Lean.Json) : Bool := ((report it).getObjVal? "rule_reports" >>= (·.getObjVal? "round-that-tests-saturation")).toOption.isSome
      match (its.zipIdx.filter fun (it, _) => marked it).getLast? with
      | some (_, i) =>
        let rest := its.drop (i + 1)
        !rest.isEmpty && rest.all fun it => match (report it).getObjVal? "changed" with
          | .ok (.bool false) => true
          | _ => false
      | none => false
    | _ => false

/-- One search: the program written to `file`, run under the limits, read as a verdict. egglog prints
each round's line as it ends only when it reads the program on its standard input, and writes its report
only when it reads a file: a search that ended without a proof is run once more from the file, to read
in the report whether the round after the bound changed anything. -/
def runSearch (file : System.FilePath) (program : String) : FProveM Verdict := do
  let run ← read
  IO.FS.writeFile file program
  let report : System.FilePath := file.toString ++ ".report.json"
  let egglog (input : String) : IO IO.Process.Output := IO.Process.output {
    cmd := "bash"
    args := #["-c", s!"ulimit -v {run.memory}; exec timeout -k 2 {run.time} \"$0\" --no-decomp {input}",
      run.egglog, file.toString, report.toString] }
  let start ← IO.monoMsNow
  let out ← egglog "< \"$1\""
  let ms := (← IO.monoMsNow) - start
  let (nums, _) := readOutput out.stdout
  let (progress, rest) := nums.splitAt run.rounds
  let stopped := (if progress.isEmpty then "in round 1" else s!"after round {progress.length}")
    ++ if run.keep then s!", in {file}" else ""
  let says (s : String) := (out.stderr.splitOn s).length > 1
  let cleanup : IO Unit := unless run.keep do
    if ← file.pathExists then IO.FS.removeFile file
    if ← report.pathExists then IO.FS.removeFile report
  if says "[ERROR]" then cleanup; return .failed s!"egglog: {clip 400 out.stderr}"
  if out.exitCode == 124 || out.exitCode == 137 then
    cleanup; return .notProved s!"the time limit of {run.time} s was reached {stopped}" ms
  if says "memory allocation" then
    cleanup; return .notProved s!"the memory limit of {run.memory} kB was reached {stopped}" ms
  if out.exitCode != 0 then cleanup; return .failed s!"egglog: {clip 400 out.stderr}"
  match progress.getLast?, rest with
  | some tick, proved :: _ =>
    if proved > 0 then cleanup; return .proved tick ms
    let again ← egglog "--save-report \"$2\" \"$1\""
    let text ← if again.exitCode == 0 && (← report.pathExists) then IO.FS.readFile report else pure ""
    cleanup
    if settledByReport text then return .notProved "the search saturated" ms
    else return .notProved s!"the bound of {run.rounds} rounds was reached" ms
  | _, _ => cleanup; return .failed s!"egglog's output was not understood: {clip 200 out.stdout}"

/-- What is decided so far. -/
structure FProgress where
  proved : List (Name × Name) := []
  admitted : List (Name × Name) := []
  modelsOk : List Name := []
  modelsBad : List Name := []
  eqnsOk : List (Name × Name) := []
  defsBad : List (Name × Name) := []
  lines : List String := []

def FProgress.tell (st : FProgress) (line : String) : FProveM FProgress := do
  (← read).tell line
  pure { st with lines := st.lines ++ [line] }

/-- What an item's typing used that is not admitted or not proved, as a line says it. -/
def FProgress.blocked (st : FProgress) (fc : FChecked) (deps : Deps) : Option String :=
  let model := (deps.models.find? (!st.modelsOk.contains ·)).map fun m => s!"it uses {m}, which is not admitted"
  let eqn := (deps.eqns.find? (!st.eqnsOk.contains ·)).map fun (h, e) => s!"it uses {declName h e}, which is not proved"
  let defn := (deps.defs.find? st.defsBad.contains).map fun (h, d) => s!"it uses {declName h d}, which is not admitted"
  model <|> eqn <|> defn

/-- The theory before the item at index `i`, with the theorems `usable`. -/
def theoryBefore (fc : FChecked) (st : FProgress) (i : Nat) (usable : List (Name × Name)) : TheoryOf :=
  let before := fc.items.take i
  let sketches := before.filterMap fun
    | .decl (.sketch _ n _) | .decl (.extend _ n _ _) => fc.c.sketch? n
    | _ => none
  let models := before.filterMap fun
    | .decl (.model _ n ..) => fc.c.morphisms.find? (·.name == n)
    | _ => none
  let thms := before.filterMap fun
    | .thm h n => fc.thm? h n
    | _ => none
  { sketches, allModels := models, models := models.filter (st.modelsOk.contains ·.name),
    eqns := fc.eqns.filter fun e => st.eqnsOk.contains (e.home, e.name) && thms.any fun t => t.home == e.home && t.name == e.name,
    theorems := thms.filterMap fun t => if !usable.contains (t.home, t.name) then none else
      match t.stmt with
      | .arrows _ _ _ steps _ => match steps.head?, steps.getLast? with
        | some l, some r => some (t, l, r)
        | _, _ => none
      | .functors .. => none }

/-- One statement posed at the generic object of `ctx`. -/
def pose (fc : FChecked) (th : TheoryOf) (ctx : Cat) (sides : EmM (Term × Term)) (tag : String) : FProveM Verdict := do
  let run ← read
  match program fc th ctx sides run.rounds with
  | .error why => pure (.failed s!"not emitted: {why}")
  | .ok text => runSearch (run.dir / s!"{tag}.egg") text

/-- Several statements in order, each named: whether all are proved, what each gave, the time; or the
fault of one that gave no verdict. -/
def poseAll (fc : FChecked) (th : TheoryOf) (ctx : Cat) (owed : List (String × EmM (Term × Term))) (tag : String) :
    FProveM (Except String (Bool × String × Nat)) := do
  let mut said : List String := []
  let mut ms := 0
  for ((what, sides), i) in owed.zipIdx do
    let v ← pose fc th ctx sides s!"{tag}.owed{i + 1}"
    ms := ms + v.ms
    match v with
    | .proved r .. => said := said ++ [s!"{what}: round {r}"]
    | .failed why => return .error s!"{what}: {why}"
    | v =>
      said := said ++ [s!"{what}: {v.brief}"]
      return .ok (false, "; ".intercalate said, ms)
  pure (.ok (true, "; ".intercalate said, ms))

/-- Prove the declarations of a checked file of the formal kernel in order, one line for each model
that owes laws, each theorem, and each definition not admitted. -/
def proveFormal (fc : FChecked) : FProveM FProgress := do
  let mut st : FProgress := {}
  for (item, i) in fc.items.zipIdx do
    match item with
    | .decl (.model _ n ..) =>
      let some m := fc.c.morphisms.find? (·.name == n) | continue
      let laws := modelDebts fc m
      if laws.isEmpty then
        st := { st with modelsOk := st.modelsOk ++ [n] }
        continue
      let th := theoryBefore fc st i st.proved
      match ← poseAll fc th (.models m.tgt) (laws.map fun l => (l.name, debtSides m l)) (mangle n) with
      | .error why => st ← FProgress.tell { st with modelsBad := st.modelsBad ++ [n] } s!"{n}: no verdict: {why}"
      | .ok (ok, said, ms) =>
      st ← if ok then FProgress.tell { st with modelsOk := st.modelsOk ++ [n] } s!"{n}: admitted (owes {said}, {ms} ms)"
        else FProgress.tell { st with modelsBad := st.modelsBad ++ [n] } s!"{n}: not admitted ({said}, {ms} ms)"
    | .defn h n =>
      let some d := fc.def? h n | continue
      if let some why := st.blocked fc d.deps then
        st ← FProgress.tell { st with defsBad := st.defsBad ++ [(h, n)] } s!"{declName h n}: not admitted: {why}"
    | .thm h n =>
      let some t := fc.thm? h n | continue
      let ref := declName h n
      if let some why := st.blocked fc t.deps then
        st ← st.tell s!"{ref}: not run: {why}"
        continue
      if t.admitted then
        st ← FProgress.tell { st with admitted := st.admitted ++ [(h, n)] } s!"{ref}: admitted, not proved"
        continue
      match t.stmt with
      | .functors _ _ _ owes _ =>
        let th := theoryBefore fc st i st.proved
        let sides (o : Owes) : EmM (Term × Term) := do
          let g := genericT t.ctx
          pure (← emitArr Word.idW g o.lhs, ← emitArr Word.idW g o.rhs)
        match ← poseAll fc th t.ctx (owes.map fun o => (o.sym, sides o)) (mangle ref) with
        | .error why => st ← st.tell s!"{ref}: no verdict: {why}"
        | .ok (ok, said, ms) =>
        st ← if ok then FProgress.tell { st with proved := st.proved ++ [(h, n)], eqnsOk := st.eqnsOk ++ [(h, n)] } s!"{ref}: proved (owes {said}, {ms} ms)"
          else st.tell s!"{ref}: not proved ({said}, {ms} ms)"
      | .arrows _ _ _ steps _ =>
        let attempt (usable : List (Name × Name)) (suffix : String) : FProveM Verdict := do
          let th := theoryBefore fc st i usable
          let pairs := steps.zip (steps.drop 1)
          let sides (l r : FTm) : EmM (Term × Term) := do
            let g := genericT t.ctx
            pure (← emitArr Word.idW g l, ← emitArr Word.idW g r)
          if let [(l, r)] := pairs then return ← pose fc th t.ctx (sides l r) s!"{mangle ref}{suffix}"
          let mut results : List Verdict := []
          for ((l, r), j) in pairs.zipIdx do
            let v ← pose fc th t.ctx (sides l r) s!"{mangle ref}{suffix}.step{j + 1}"
            results := results ++ [v]
            unless v.isProved do break
          let ms := (results.map Verdict.ms).foldl (· + ·) 0
          let each := results.zipIdx.map fun (v, j) => match v with
            | .proved r .. => s!"{j + 1} round {r}"
            | v => s!"{j + 1} {v.brief}"
          if results.all Verdict.isProved then
            pure (.proved ((results.map Verdict.round).foldl max 0) ms s!", chain of {pairs.length} steps: {"; ".intercalate each}")
          else match results.getLast? with
            | some (.failed why) => pure (.failed why)
            | _ => pure (.notProved s!"step {results.length} of {pairs.length} not proved" ms s!": {"; ".intercalate each}")
        let plain ← attempt st.proved ""
        let (v, note) ← if plain.isProved || st.admitted.isEmpty then pure (plain, "")
          else do
            let helped ← attempt (st.proved ++ st.admitted) ".admitted"
            let names := ", ".intercalate (st.admitted.map fun (h, n) => declName h n)
            pure (if helped.isProved then (helped, s!"; with the admitted {names}") else (plain, ""))
        st ← st.tell s!"{ref}: {v.show}{note}"
        if v.isProved then
          st := if note.isEmpty then { st with proved := st.proved ++ [(h, n)] } else { st with admitted := st.admitted ++ [(h, n)] }
    | _ => continue
  pure st

end Lawvere.Lang.Formal
