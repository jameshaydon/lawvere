import LawvereNext.Lang.Certify
import LawvereNext.Lang.FormalProve

/-!
# The command line

- lawvere check FILE prints the checked declarations in canonical source form and what is not
  decided: the obligations, and what definitions and theorems owe, which `prove` must prove
  before they are admitted;
- lawvere run FILE prints the value of each item of the file that asks for one (saying so when it
  uses a definition that owes equations, not admitted), then each law at each model as tested on
  samples;
- lawvere prove FILE prints one line for each theorem of the file, in order, each as it is
  decided: proved, not proved and why the search ended, refuted by a sample, or admitted. Options,
  before the file:
  --keep DIR leaves the emitted egglog theories in DIR; --no-samples gives every theorem to
  the prover, none being run on samples first; --time S and --memory KB set the limits of each
  run of egglog (120 s and 16000000 kB);
- lawvere certify FILE proves the file as prove does, with the same lines, then writes a Lean
  certificate of each
  theorem and each definition's debt that egglog gives a derivation of (LawvereNext/Lang/Certify.lean)
  and checks it with `lake lean`, run in the working directory; one line for each, printed once
  Lean has checked the whole file, by which each is decided. Options:
  --keep DIR (the theories, their proofs and the Lean file; otherwise a temporary directory),
  --no-samples, --time S and --memory KB as for prove, --lean-time S for the Lean check (600 s), --proof-time S for egglog --proofs on each theory (900 s), --lean-times to estimate each certificate's
  share of the check (by checking each prefix of the file twice),
  and --reuse, which takes the theories and proofs already in DIR instead of proving again. It
  exits 0 only when every statement it attempts is certified or has no derivation, and (without
  --reuse) every statement the prover proved is certified;
- lawvere prelude prints the prelude of the prover.

Each prints the first error of the file instead, prefixed by the file.
-/

open Lawvere.Lang

/-- Print a line at once: what a run has decided is on the output even when it is stopped. -/
def printNow (line : String) : IO Unit := do
  let out ← IO.getStdout
  out.putStrLn line
  out.flush

def withChecked (file : String) (act : Checked → IO UInt32) : IO UInt32 := do
  match checkSource (← IO.FS.readFile file) with
  | .ok c => act c
  | .error e =>
    IO.eprintln s!"{file}:{e.show}"
    pure 1

/-- Whether the file goes to the formal kernel: it declares a functor, or `--formal` asks for it. A file
that cannot be read goes to the other path, which reports the error. -/
def formalFile (file : String) (asked : Bool) : IO Bool := do
  if asked then return true
  match readDecls (← IO.FS.readFile file) with
  | .ok decls => pure (Formal.isFormal decls)
  | .error _ => pure false

def withFormal (file : String) (act : Formal.FChecked → IO UInt32) : IO UInt32 := do
  match Formal.checkFormalSource (← IO.FS.readFile file) with
  | .ok c => act c
  | .error e =>
    IO.eprintln s!"{file}:{e.show}"
    pure 1

def checkCmd (file : String) (asked : Bool) : IO UInt32 := do
  if ← formalFile file asked then withFormal file fun c => do IO.println c.report; pure 0
  else withChecked file fun c => do IO.println c.report; pure 0

/-- The options of `prove`. -/
structure ProveOptions where
  keep : Option String := none
  sample : Bool := true
  time : Nat := timeLimit
  memory : Nat := memoryLimit
  /-- The rounds of each search of the formal kernel. -/
  rounds : Nat := Formal.formalRounds
  /-- Read the file as one of the formal kernel, whether or not it declares a functor. -/
  formal : Bool := false

/-- `lawvere prove` on a file of the formal kernel. -/
def proveFormalFile (o : ProveOptions) (file : String) : IO UInt32 :=
  withFormal file fun c => do
    let some egglog ← findEgglog
      | do IO.eprintln "egglog not found: set LAWVERE_EGGLOG, or build it at .tools/egglog/bin/egglog"
           pure 3
    let run (dir : System.FilePath) (keep : Bool) : IO Unit :=
      discard <| (Formal.proveFormal c).run { egglog, dir, keep, time := o.time, memory := o.memory, rounds := o.rounds, tell := printNow }
    match o.keep with
    | some dir => do IO.FS.createDirAll dir; run dir true
    | none => IO.FS.withTempDir (run · false)
    pure 0

def prove (o : ProveOptions) (file : String) : IO UInt32 := do
  if ← formalFile file o.formal then return ← proveFormalFile o file
  withChecked file fun c => do
    let some egglog ← findEgglog
      | do IO.eprintln "egglog not found: set LAWVERE_EGGLOG, or build it at .tools/egglog/bin/egglog"
           pure 3
    let run (dir : System.FilePath) (keep : Bool) : IO Unit :=
      discard <| (proveAllState c o.sample).run { egglog, dir, keep, time := o.time, memory := o.memory, tell := printNow }
    match o.keep with
    | some dir => do IO.FS.createDirAll dir; run dir true
    | none => IO.FS.withTempDir (run · false)
    pure 0

structure CertifyOptions where
  prove : ProveOptions := {}
  reuse : Bool := false
  leanTime : Nat := 600
  /-- The limit of egglog's `--proofs` on one theory: its proof output, not its search, is the cost. -/
  proofTime : Nat := 900
  measure : Bool := false

def certify (o : CertifyOptions) (file : String) : IO UInt32 :=
  withChecked file fun c => do
    let some egglog ← findEgglog
      | do IO.eprintln "egglog not found: set LAWVERE_EGGLOG, or build it at .tools/egglog/bin/egglog"
           pure 3
    let base := (System.FilePath.mk file).fileStem.getD "file"
    let go (dir : System.FilePath) : IO UInt32 := do
      let proved ← if o.reuse then pure none else do
        some <$> (proveAll c o.prove.sample).run { egglog, dir, keep := true, time := o.prove.time, memory := o.prove.memory, tell := printNow }
      let (lines, ok) ← Certify.certifyFile c { dir, egglog, time := o.proofTime, memory := o.prove.memory, reuse := o.reuse } base o.leanTime o.measure proved
      lines.forM IO.println
      -- 0 only when every statement with a derivation is certified, in a file Lean checks whole
      pure (if ok then 0 else 1)
    match o.prove.keep with
    | some dir => do IO.FS.createDirAll dir; go dir
    | none => IO.FS.withTempDir go

def main (args : List String) : IO UInt32 := do
  match args with
  | ["check", file] => checkCmd file false
  | ["check", "--formal", file] => checkCmd file true
  | ["run", file] => withChecked file fun c => do IO.println ("\n".intercalate c.results); pure 0
  | ["run", "--using", p, file] => withChecked file fun c => do
    -- what runs is selected only once the prover has proved its squares
    let some egglog ← findEgglog
      | do IO.eprintln "egglog not found: set LAWVERE_EGGLOG, or build it at .tools/egglog/bin/egglog"
           pure 3
    let st ← IO.FS.withTempDir fun dir => (proveAllState c).run { egglog, dir, keep := false }
    match c.usingProved p st with
    | .ok (c, note) => do IO.println ("\n".intercalate (note :: c.results)); pure 0
    | .error e => do IO.eprintln s!"{file}: {e}"; pure 1
  | "prove" :: rest => options {} rest
  | ["prelude"] => do IO.print prelude; pure 0
  | "certify" :: rest => certifyOpts {} rest
  | _ =>
    usage
where
  usage : IO UInt32 := do
    IO.eprintln "usage: lawvere check [--formal] FILE, lawvere run FILE, lawvere prove [--keep DIR] [--no-samples] [--time S] [--memory KB] [--rounds N] [--formal] FILE, lawvere certify [--keep DIR] [--reuse] [--no-samples] [--lean-times] [--time S] [--memory KB] [--lean-time S] [--proof-time S] FILE, or lawvere prelude"
    pure 2
  options (o : ProveOptions) : List String → IO UInt32
    | "--keep" :: dir :: rest => options { o with keep := some dir } rest
    | "--no-samples" :: rest => options { o with sample := false } rest
    | "--time" :: n :: rest => match n.toNat? with
      | some n => options { o with time := n } rest
      | none => usage
    | "--memory" :: n :: rest => match n.toNat? with
      | some n => options { o with memory := n } rest
      | none => usage
    | "--rounds" :: n :: rest => match n.toNat? with
      | some n => if n == 0 then usage else options { o with rounds := n } rest
      | none => usage
    | "--formal" :: rest => options { o with formal := true } rest
    | [file] => prove o file
    | _ => usage
  certifyOpts (o : CertifyOptions) : List String → IO UInt32
    | "--keep" :: dir :: rest => certifyOpts { o with prove.keep := some dir } rest
    | "--no-samples" :: rest => certifyOpts { o with prove.sample := false } rest
    | "--reuse" :: rest => certifyOpts { o with reuse := true } rest
    | "--lean-times" :: rest => certifyOpts { o with measure := true } rest
    | "--time" :: n :: rest => match n.toNat? with
      | some n => certifyOpts { o with prove.time := n } rest
      | none => usage
    | "--memory" :: n :: rest => match n.toNat? with
      | some n => certifyOpts { o with prove.memory := n } rest
      | none => usage
    | "--lean-time" :: n :: rest => match n.toNat? with
      | some n => certifyOpts { o with leanTime := n } rest
      | none => usage
    | "--proof-time" :: n :: rest => match n.toNat? with
      | some n => certifyOpts { o with proofTime := n } rest
      | none => usage
    | [file] => certify o file
    | _ => usage
