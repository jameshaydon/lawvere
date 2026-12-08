import LawvereNext.Lang.Prove
import Std.Data.HashMap
import Std.Data.HashSet

/-!
# Certificates: egglog's derivations checked by Lean against the program's meaning

For each theorem the prover proved, and each equation a definition owed, a Lean file states the
equation of the source under the Lean meaning of LawvereNext/Cert/Meaning.lean and proves it by
the steps of egglog's derivation (egglog run with `--proofs` on the kept theory). Two readings:

- The reading of the source, which is trusted: the checked program as Lean declarations, an
  object a type, an arrow a function, a data type an inductive with its fold and its action on
  arrows, a definition over a sketch a function of the sketch's symbols it reads (and of the laws
  its value may rest on), a theorem an equation for every model of the sketch's whole signature
  under the laws stated before it (a symbol whose type uses a definition declared after it left
  out, which only strengthens it).
- The reading of egglog's terms, which is not: each step of a derivation is a lemma of
  LawvereNext/Cert/Rules.lean, a lemma proved for each data type, or an unfolding Lean checks by
  `rfl`, at the step's substitution, and Lean types every term again. A typing, purity or demand
  fact of the theory is never read: a step that needs one holds in Lean by the types of its
  terms, or does not hold. An arrow at a stage is read pointwise: at each point of the stage, an
  arrow of the base.

An induction becomes one induction principle of the data type, over the source with a hole at the
component the prover inducted on, one scope a case; the equations a cocone owes become the proof
its mediating arrow is built with, so that a definition not certified is not defined. The only
assumption a step may carry is reflexivity, the hypothesis of its scope, a law of its sketch, a
theorem certified before it, or an admitted statement, which is then a hypothesis of the
certificate that its line names.
-/

namespace Lawvere.Lang.Certify

open Lawvere.Lang

/-! ## egglog's proofs -/

/-- egglog's output for a `prove` command: the shared terms and proofs by name, and the proof. -/
structure EProof where
  lets : Std.HashMap String SExp
  root : SExp

def readEProof (out : String) : Except String EProof := do
  let xs ← match readSExps out with
    | .ok xs => pure xs
    | .error e => throw s!"egglog's proof is not read: {e.pos.show}: {e.msg}"
  let mut lets : Std.HashMap String SExp := {}
  let mut root : Option SExp := none
  for x in xs do
    match x with
    | .list _ [.atom _ "let", .atom _ n, body] => lets := lets.insert n body
    | .list _ _ => root := some x
    | _ => pure ()
  -- the shared names must form no cycle: every reading of the proof then ends
  let refs (b : SExp) : List String :=
    let rec go : SExp → List String
      | .atom _ n => if lets.contains n then [n] else []
      | .list _ xs => xs.flatMap go
      | _ => []
    go b
  let mut state : Std.HashMap String Bool := {}
  -- each name is expanded once, pushing its references and itself: the work is bounded by them
  let work := 2 * (lets.size + lets.fold (fun acc _ b => acc + (refs b).length) 0) + 4
  for (n, _) in lets.toList do
    let mut stack : List (String × Bool) := [(n, false)]
    let mut fuel := work
    while !stack.isEmpty && fuel > 0 do
      fuel := fuel - 1
      match stack with
      | (k, true) :: rest => state := state.insert k true; stack := rest
      | (k, false) :: rest =>
        match state.get? k with
        | some true => stack := rest
        | some false => throw s!"the shared terms of egglog's proof form a cycle at {k}"
        | none =>
          state := state.insert k false
          stack := ((refs (lets.getD k default)).map ((·, false))) ++ (k, true) :: rest
      | [] => pure ()
    if !stack.isEmpty then throw "the shared terms of egglog's proof are not read: too many"
  match root with
  | some r => pure ⟨lets, r⟩
  | none => throw "egglog printed no proof"

/-- The expression a name stands for, through the shared ones. -/
def EProof.resolve (p : EProof) (s : SExp) : SExp :=
  go p.lets.size s
where
  -- a chain of names longer than there are names is a cycle: left as a name, which reads as nothing
  go : Nat → SExp → SExp
    | n + 1, s@(.atom _ k) => match p.lets.get? k with
      | some b => go n b
      | none => s
    | _, s => s

/-- The expression with every shared name expanded: the term it stands for. -/
partial def EProof.expand (p : EProof) (s : SExp) : SExp :=
  match p.resolve s with
  | .list q xs => .list q (xs.map p.expand)
  | s => s

/-- The same term, as printed. -/
def EProof.same (p : EProof) (a b : SExp) : Bool := (p.expand a).show == (p.expand b).show

/-- The head and arguments of a term. -/
def EProof.headArgs (p : EProof) (s : SExp) : Option (String × List SExp) :=
  match p.resolve s with
  | .list _ (.atom _ f :: args) => some (f, args)
  | .atom _ f => some (f, [])
  | _ => none

/-! ## The reading of the source -/

/-- A generated Lean identifier: `l_`, the kind of what it names, `_`, and the source name with
`_`, `.` and `-` written `_u`, `_d` and `_h`, and every other character but an ASCII letter or
digit as `_x`, its hexadecimal code and `_`. The kinds are disjoint, the encoding injective, and no
generated name is a name of the library or of Lean: what a source name means cannot be captured,
and no text of a source name or of egglog's reaches Lean but letters, digits and underscores. -/
def enc (n : String) : String :=
  let hex (k : Nat) : String := String.ofList (Nat.toDigits 16 k)
  String.join (n.toList.map fun c =>
    if c.toNat < 128 && c.isAlphanum then c.toString
    else if c == '_' then "_u" else if c == '.' then "_d" else if c == '-' then "_h"
    else s!"_x{hex c.toNat}_")

def ident (kind : String) (n : String) : String := s!"l_{kind}_{enc n}"

/-- A declaration of a sketch, by its sketch's name and its own, apart by `_s`, which no encoding
holds (names may hold dots). -/
def identIn (kind : String) (sk n : Name) : String :=
  if sk.isEmpty then ident kind n else s!"l_{kind}_{enc sk}_s{enc n}"

/-- The i-th equation a declaration owes, or the i-th step of a chain, its admission. -/
def identNth (kind : String) (sk n : Name) (i : Nat) : String := s!"{identIn kind sk n}_n{i}"

/-- A name of a kind for a path of components, each encoded and apart by `_s`, which no encoding
holds. -/
def identPath (kind : String) (parts : List String) : String := s!"l_{kind}_{"_s".intercalate (parts.map enc)}"

/-- A name of this program's own (a lemma of the library), quoted. -/
def q (n : String) : String := "«" ++ n ++ "»"

/-- Lean names of the declarations: each kind its own, since Lawvere's definitions, theorems and
laws have separate namespaces. -/
def declName (sk : Name) (n : Name) : String := identIn "def" sk n
def thmName (sk : Name) (n : Name) : String := identIn "thm" sk n
def dataName (d : Name) : String := ident "T" d
def ctorName (d c : Name) : String := identIn "C" d c
def foldName (d : Name) : String := ident "Fold" d
def foldInName (d : Name) : String := ident "FoldIn" d
def covName (d : Name) : String := ident "cov" d
def indName (d : Name) : String := ident "ind" d

/-- What a name of the source stands for where a declaration is read: each object symbol and
object variable a type, each arrow symbol an arrow, each law a proof, and the data types, the
definitions and their sketches. -/
structure SEnv where
  c : Checked
  sk : Sketch
  obs : List (Name × String) := []
  /-- The object variables of the declaration, apart from the symbols. -/
  vars : List (Name × String) := []
  ars : List (Name × String) := []
  /-- The proofs of the laws, in the order the sketch states them. -/
  laws : List String := []
  /-- The proofs that the mediating arrows of the declaration being read commute. -/
  owed : List String := []
  /-- The data types free on the sketch, by their object: as data types of the file whose
  parameters are the sketch's object symbols. -/
  sdatas : List (Name × PData) := []
  /-- The admitted statements each definition rests on, by its home and name: the hypotheses it
  takes after its laws (an admitted definition's are the proofs of its cones). -/
  defHyps : List ((Name × Name) × List String) := []
  /-- How many binders the reading is under: the name of the next. -/
  depth : Nat := 0
  /-- The laws each definition takes, by its home and name: those stated before it when it has a
  cone (whose proof may rest on them) or uses a definition that takes laws; else none, its value
  not resting on any. -/
  defLaws : List ((Name × Name) × List String) := []
  /-- The arrow symbols each definition takes (`usedArs`), by its home and name. -/
  defArs : List ((Name × Name) × List Name) := []

def SEnv.ob (env : SEnv) (o : Name) : Except String String :=
  match env.obs.lookup o, env.sdatas.lookup o with
  | some _, some _ => throw s!"{o} is both an object symbol and a data type here"
  | some t, none => pure t
  | none, some d => do
    -- a data type free on the sketch: at the sketch's object symbols
    let ps ← d.params.mapM fun x => match env.obs.lookup x with
      | some t => pure t
      | none => throw s!"the object {x} has no reading here"
    pure (if ps.isEmpty then ident "T" d.name else s!"({ident "T" d.name}{String.join (ps.map (" " ++ ·))})")
  | none, none => throw s!"the object {o} has no reading here"

/-- A data type free on a sketch as a data type of the file: its parameters the sketch's object
symbols, the object it defines itself; its name the sketch's and the object's, apart by `(`,
which no source name holds, so that no data type of the file has its name or any name derived
from it. -/
def freeData (sk : Sketch) (d : Data) : Except String (Name × PData) := do
  let [(_, o)] := d.sorts | throw s!"the data type {d.name} defines several objects"
  let name := s!"{sk.name}({o}"
  let σ := (o, Ty.app name (sk.obs.map Ty.var)) :: sk.obs.map fun x => (x, Ty.var x)
  pure (o, { name, params := sk.obs, ctors := d.ctors.map fun (k, dom, _) => (k, dom.subst σ), seq := d.seq })

/-- The data types free on a sketch, each read in the sketch that declares it, with the object it
defines. -/
def homeDatas (c : Checked) : List (Name × Name × PData) :=
  c.placed.filterMap fun (sk, p) => match p with
    | .data d => (freeData sk d).toOption.map fun (o, pd) => (sk.name, o, pd)
    | _ => none

/-- The data types free on the sketch `sk` (its own, and those it has from the sketch it extends),
by their object. -/
def sketchDatas (c : Checked) (sk : Sketch) : List (Name × PData) :=
  sk.datas.filterMap fun d => (homeDatas c).findSome? fun (_, o, pd) => if pd.seq == d.seq && d.defines o then some (o, pd) else none

/-- Every data type, by egglog's name of its object: those of the file, and those free on a sketch
in each sketch that has it. -/
def allDatas (c : Checked) : List (String × PData) :=
  c.datas.map (fun d => ("T." ++ mangle d.name, d))
    ++ c.sketches.flatMap fun s => (sketchDatas c s).map fun (o, pd) => (s!"T.{mangle s.name}.{mangle o}", pd)

def isBoolRow : List (Name × Ty) → Bool
  | [("false", .row .record []), ("true", .row .record [])] => true
  | _ => false

mutual

/-- An object: a Lean type. `self` reads the data type being declared as the carrier of a fold. -/
partial def sob (env : SEnv) (t : Ty) (self : Option (Name × String) := none) : Except String String :=
  match t with
  | .sym o => env.ob o
  | .var x => match env.vars.lookup x with
    | some t => pure t
    | none => throw s!"the object variable {x} has no reading here"
  | .app d args =>
    match self with
    | some (n, r) => if n == d then pure r else app d args
    | none => app d args
  | .row .record r => prod r
  | .row .variant r =>
    if isBoolRow r then pure "Bool" else sum r
  | .exp a b => do pure s!"({← sob env a self} → {← sob env b self})"
  | .dia k _ vs es => do
    let d ← sdia env vs es
    pure (if k == .variant then s!"(Colim {d})" else s!"(Lim {d})")
where
  app (d : Name) (args : List Ty) : Except String String := do
    if args.isEmpty then pure (dataName d)
    else pure s!"({dataName d} {" ".intercalate (← args.mapM (sob env · self))})"
  prod : List (Name × Ty) → Except String String
    | [] => pure "Unit"
    | [(_, a)] => sob env a self
    | (_, a) :: rest => do pure s!"({← sob env a self} × {← prod rest})"
  sum : List (Name × Ty) → Except String String
    | [] => pure "Empty"
    | [(_, a)] => sob env a self
    | (_, a) :: rest => do pure s!"({← sob env a self} ⊕ {← sum rest})"

/-- A diagram: its vertices in canonical order, its edges by the indices of their ends. -/
partial def sdia (env : SEnv) (vs : List (Name × Ty)) (es : List (Name × Name × Tm Ty)) : Except String String := do
  let some (_, v0) := vs.head? | throw "a diagram with edges and no vertex"
  let rest ← (vs.drop 1).mapM fun (_, a) => sob env a
  let index (l : Name) : Except String Nat := match vs.findIdx? (·.1 == l) with
    | some i => pure i
    | none => throw s!"no vertex {l}"
  let edges ← es.mapM fun (s, t, e) => do
    pure s!"Edge.mk {← index s} {← index t} {← sarr env none e}"
  pure s!"(Dia.mk {← sob env v0} [{", ".intercalate rest}] [{", ".intercalate edges}])"

/-- An arrow: in the empty context a function from its source, in the context `E` a function from
the pair of `E` and its source. -/
partial def sarr (env : SEnv) (cx : Option Ty) (t : Tm Ty) : Except String String := do
  let wk (f : String) (a : Ty) : Except String String := do
    match cx with
    | none => pure f
    | some e => pure s!"(Wkn {← sob env e} {← sob env a} {f})"
  match t with
  | .id a => wk s!"(Idn {← sob env a})" a
  | .seq f g =>
    match cx with
    | none => pure s!"(Comp {← sarr env cx f} {← sarr env cx g})"
    | some _ => pure s!"(SeqIn {← sarr env cx f} {← sarr env cx g})"
  | .sym s _ b =>
    if cx.isSome then throw s!"the symbol {s} in a context" else
    -- a constructor of a data type free on the sketch, by the checked target, or an arrow symbol:
    -- a name that could be either is refused, the checked tree not saying which
    -- (classified by the sketch's data type and the checked target first: a constructor of a data
    -- type not read has no reading)
    let ctor := match b with
      | .sym o => (env.sk.dataOf o).bind fun dd =>
        (dd.ctors.find? fun (c : Name × Ty × Ty) => dd.symbol c.1 == s).map fun (c : Name × Ty × Ty) => (o, c.1)
      | _ => none
    match ctor, env.ars.lookup s with
    | some _, some _ => throw s!"{s} is both an arrow symbol and a constructor here"
    | some (o, k), none => do
      let some pd := env.sdatas.lookup o | throw s!"the constructor {s} of a data type not read"
      let ps ← pd.params.mapM env.ob
      pure s!"({ctorName pd.name k}{String.join (ps.map (" " ++ ·))})"
    | none, some f => pure f
    | none, none => throw s!"the arrow {s} has no reading here"
  | .wk c f =>
    match cx with
    | some e => pure s!"(Wkn {← sob env e} {← sob env f.src} {← sarr env none f})"
    | none => if c.isUnit then sarr env none f else throw "a weakening into a context outside one"
  | .defn home d inst a _ =>
    -- in a context, a definition declared in it: from the pair of the context and its source; in
    -- the empty context, one declared in a context that its instance makes the unit, after the
    -- pair of the unit and the source
    match cx, env.c.defn? home d with
    | none, some (_, dd) =>
      if !dd.ctx.isUnit && (dd.ctx.inst (dd.vars.zip inst)).isUnit then do
        let aT ← sob env a
        pure s!"(Comp (Pair (Bang {aT}) (Idn {aT})) {← defnRef env home d inst true})"
      else defnRef env home d inst false
    | _, _ => defnRef env home d inst cx.isSome
  | .con d c a b => do
    let pars ← match b with
      | .app _ args => args.mapM (sob env)
      | _ => throw s!"the constructor {c} of {d} into {b.show}"
    wk s!"({ctorName d c}{String.join (pars.map (" " ++ ·))})" a
  | .proj l a _ =>
    match a with
    | .row .record r => do wk (← proj r l) a
    | .dia .record _ vs es => do
      let some i := vs.findIdx? (·.1 == l) | throw s!"no vertex {l}"
      wk s!"(Leg {← sdia env vs es} {i})" a
    | _ => throw s!"a projection out of {a.show}"
  | .inj l a b =>
    match b with
    | .row .variant r => do wk (← inj r l) a
    | .dia .variant _ vs es => do
      let some i := vs.findIdx? (·.1 == l) | throw s!"no vertex {l}"
      wk s!"(Coleg {← sdia env vs es} {i})" a
    | _ => throw s!"an injection into {b.show}"
  | .cone a _ legs => do
    let fs ← legs.mapM fun (_, f) => sarr env cx f
    match fs.reverse with
    | [] => pure s!"(Bang {← sob env (match cx with | some e => Ty.pair e a | none => a)})"
    | last :: before => pure (before.foldl (fun acc f => s!"(Pair {f} {acc})") last)
  | .case a _ legs => do
    let some r := (match a with | .row .variant r => some r | _ => none)
      | throw s!"cases out of {a.show}"
    let fs ← legs.mapM fun (_, f) => sarr env cx f
    if isBoolRow r then
      match fs with
      | [onFalse, onTrue] => pure (if cx.isSome then s!"(CaseBC {onTrue} {onFalse})" else s!"(CaseBool {onTrue} {onFalse})")
      | _ => throw "cases out of the Booleans"
    else match fs.reverse with
      | [] => if cx.isSome then throw "cases out of the empty variant in a context" else pure "Absurd"
      | last :: before =>
        let k := if cx.isSome then "CaseC" else "Case"
        pure (before.foldl (fun acc f => s!"({k} {f} {acc})") last)
  | .lit .. => throw "a numeral of the host"
  | .fold d0 a b legs => do
    let (d, pars) ← match a, env.sdatas.lookup d0 with
      | .app _ args, _ => do pure (d0, ← args.mapM (sob env))
      | .sym _, some pd => do pure (pd.name, ← pd.params.mapM env.ob)
      | _, _ => throw s!"a fold out of {a.show}"
    let fs ← legs.mapM fun (_, f) => sarr env cx f
    let name := if cx.isSome then foldInName d else foldName d
    let e ← match cx with
      | some e => do pure [← sob env e]
      | none => pure []
    pure s!"({name}{String.join ((pars ++ e ++ [← sob env b] ++ fs).map (" " ++ ·))})"
  | .map t a b fs =>
    match a, b with
    | .app _ xs, .app _ ys => do
      let objs ← (xs ++ ys).mapM (sob env)
      let arrows ← fs.mapM (sarr env cx)
      match cx with
      | none => pure s!"({ident "Map" t}{String.join ((objs ++ arrows).map (" " ++ ·))})"
      | some e => pure s!"({ident "MapIn" t}{String.join ((objs ++ [← sob env e] ++ arrows).map (" " ++ ·))})"
    | _, _ => throw s!"the action of {t} between objects that are not {t}"
  | .at m src gam fctx obs ars _ f a _ => do
    let some srcSk := env.c.sketch? src | throw s!"no sketch {src}"
    -- (at a model of a sketch with laws, a definition that takes them has no proof of them: the
    -- prover tests a model's laws on samples, it does not prove them)
    -- The images of a model in a context are arrows in it, from the pair of the context and the
    -- symbol's source; an expression in a context is read in it. Either context is the
    -- expression's around.
    let gcx := if gam.isUnit then none else some gam
    let fcx := if fctx.isUnit then none else some fctx
    if gcx.isSome && fcx.isSome then throw "at a model in a context, of an expression in a context"
    if let some g := gcx then
      if !(cx.any (·.beq g)) then throw "at a model in a context other than the expression's"
    let obs' ← obs.mapM fun (o, a) => do pure (o, ← sob env a)
    let ars' ← ars.mapM fun (s, g) => do pure (s, ← sarr env gcx g)
    -- the scope of the expression: at a model in place, the images beside the sketch around (a
    -- reference made here: its instance is the caller's); at a model declared before, the
    -- model's source at the images
    -- (at a model in place, a symbol of the source it does not list is the one of the sketch around
    -- of the same name only where the two are one symbol, of one home, as the prover has it)
    let same (x : Name) (isAr : Bool) : Bool := env.c.homeOf env.sk x isAr == env.c.homeOf srcSk x isAr
    let aroundObs := env.obs.filter fun (o, _) => srcSk.obs.contains o && same o false
    let aroundArs := env.ars.filter fun (x, _) => (srcSk.ars.lookup x).isSome && same x true
    let scope (images : List (Name × String)) : SEnv :=
      if m.isEmpty then { env with sk := srcSk, obs := obs' ++ aroundObs, ars := images ++ aroundArs, laws := [], depth := env.depth + 1, sdatas := sketchDatas env.c srcSk }
      else { env with sk := srcSk, obs := obs', vars := [], ars := images, laws := [], depth := env.depth + 1, sdatas := sketchDatas env.c srcSk }
    let inner (env' : SEnv) (cx' : Option Ty) : Except String String :=
      match m, f with
      | "", .defn home d inst _ _ => do defnWith env' home d (← inst.mapM (sob env)) cx'.isSome
      | "", _ => throw "at a model in place of an expression"
      | _, _ => sarr env' cx' f
    match gcx with
    | none =>
      let r ← inner (scope ars') fcx
      if fcx.isSome then pure r else wk r a
    | some _ =>
      -- At each point of the context, the expression at the images there. The binder is named by
      -- the reading's depth and what is read under it is deeper: an image's text, open only in
      -- this binder, is never under another of its name.
      let q := s!"l_q{env.depth}"
      let images := ars'.map fun (s, g) => (s, s!"(Pt {g} (Prod.fst {q}))")
      pure s!"(fun {q} => {← inner (scope images) none} (Prod.snd {q}))"
  | .ask a _ =>
    match cx with
    | some e => pure s!"(Fst {← sob env e} {← sob env a})"
    | none => throw "ask outside a context"
  | .run a _ f => do
    let some (e, _) := (match a with | .row .record [("1", e), ("2", x)] => some (e, x) | _ => none)
      | throw s!"run from {a.show}"
    let inner ← sarr env (some e) f
    wk inner a
  | .sub u f =>
    match cx with
    | some e => do
      let e' := u.tgt
      let _ := e
      pure s!"(SubIn {← sarr env none u} {← sarr env (some e') f})"
    | none => throw "sub outside a context"
  | .curry a _ f =>
    match cx with
    | none => pure s!"(Curry {← sarr env none f})"
    | some _ => do let _ := a; pure s!"(CurryIn {← sarr env cx f})"
  | .ev a _ => do
    let some (p, bb) := (match a with
      | .row .record [("1", .exp p bb), ("2", _)] => some (p, bb)
      | _ => none) | throw s!"ev from {a.show}"
    wk s!"(Apply {← sob env p} {← sob env bb})" a
  | .leg k _ l a b =>
    match k, a, b with
    | .record, .dia .record _ vs es, _ => do
      let some i := vs.findIdx? (·.1 == l) | throw s!"no vertex {l}"
      wk s!"(Leg {← sdia env vs es} {i})" a
    | .variant, _, .dia .variant _ vs es => do
      let some i := vs.findIdx? (·.1 == l) | throw s!"no vertex {l}"
      wk s!"(Coleg {← sdia env vs es} {i})" a
    | .record, .row .record r, _ => do wk (← proj r l) a
    | .variant, _, .row .variant r => do wk (← inj r l) a
    | _, _, _ => throw "a leg of what is not a limit"
  | .mediate k _ _ mcx legs a b => do
    -- A cone in a context is the cone from the pair of the context and its source, its legs in
    -- the context; a cocone in a context is, at each point of the context, the cocone there. A
    -- cone of the empty context used in one does not read it.
    let inCx := if mcx.isUnit then none else some mcx
    if let some m := inCx then
      if !(cx.any (·.beq m)) then throw "a cone in a context other than the expression's"
    let fs ← legs.mapM fun (_, f) => sarr env inCx f
    let tuple := match fs.reverse with
      | [] => "()"
      | last :: before => before.foldl (fun acc f => s!"({f}, {acc})") last
    let med ← match k, a, b with
      | .variant, .dia .variant _ vs es, _ => do
        let d ← sdia env vs es
        pure s!"({if inCx.isSome then "CoMedC" else "CoMed"} {d} {tuple} {← admitted env})"
      | .record, _, .dia .record _ vs es => do
        let d ← sdia env vs es
        pure s!"(Med {d} {tuple} {← admitted env})"
      | _, _, _ => throw "a mediating arrow of a discrete diagram"
    if inCx.isSome then pure med else wk med a
  | .split g _ _ => do
    if cx.isSome then throw "a split in a context"
    let f ← sarr env none g
    match g.tgt with
    | .row .variant r =>
      if isBoolRow r then pure s!"(SplitBool {f})"
      else if r.length == 2 then pure s!"(SplitSum {f})"
      else throw "a split into a variant of other than two alternatives"
    | _ => throw "a split of an arrow not into a variant"
  | .foldM .. | .atM .. => throw "a fold out of a free model with laws, or a model expression, is not read yet"
where
  proj (r : List (Name × Ty)) (l : Name) : Except String String := do
    let some i := r.findIdx? (·.1 == l) | throw s!"no field {l}"
    let objs ← r.mapM fun (_, a) => sob env a
    let rec go : List String → Nat → String
      | [], _ => "(Idn Unit)"
      | [a], _ => s!"(Idn {a})"
      | a :: rest, 0 => s!"(Fst {a} {prodOf rest})"
      | a :: rest, i + 1 => s!"(Comp (Snd {a} {prodOf rest}) {go rest i})"
    pure (go objs i)
  inj (r : List (Name × Ty)) (l : Name) : Except String String := do
    if isBoolRow r then return (if l == "true" then "Tru" else "Fls")
    let some i := r.findIdx? (·.1 == l) | throw s!"no alternative {l}"
    let objs ← r.mapM fun (_, a) => sob env a
    let rec go : List String → Nat → String
      | [], _ => "(Idn Empty)"
      | [a], _ => s!"(Idn {a})"
      | a :: rest, 0 => s!"(Inl {a} {sumOf rest})"
      | a :: rest, i + 1 => s!"(Comp {go rest i} (Inr {a} {sumOf rest}))"
    pure (go objs i)
  prodOf : List String → String
    | [] => "Unit"
    | [a] => a
    | a :: rest => s!"({a} × {prodOf rest})"
  sumOf : List String → String
    | [] => "Empty"
    | [a] => a
    | a :: rest => s!"({a} ⊕ {sumOf rest})"

/-- A definition, used with the symbols of its sketch as they read here. -/
partial def defnRef (env : SEnv) (home d : Name) (inst : List Ty) (inCx : Bool := false) : Except String String := do
  defnWith env home d (← inst.mapM (sob env)) inCx

/-- A definition at objects, its sketch's symbols as they read here; `inCx` when it is used in a
context, which must be the one it is declared in. -/
partial def defnWith (env : SEnv) (home d : Name) (inst : List String) (inCx : Bool := false) : Except String String := do
  let some (hsk, dd) := env.c.defn? home d | throw s!"no definition {d} of {home}"
  if dd.ctx.isUnit == inCx then
    throw (if inCx then s!"the definition {d}, of the empty context, in a context" else s!"the definition {d}, declared in a context, outside it")
  let obs ← hsk.obs.mapM env.ob
  let taken := (env.defArs.lookup (home, d)).getD (hsk.ars.map (·.1))
  let ars ← (hsk.ars.filter (taken.contains ·.1)).mapM fun (s, _) => match env.ars.lookup s with
    | some f => pure f
    | none => throw s!"the arrow {s} has no reading here"
  -- the laws the definition takes, each a hypothesis here too
  let laws := (env.defLaws.lookup (home, d)).getD ((hsk.laws.filter (·.seq < dd.seq)).map fun l => ident "law" l.name)
  if !laws.all env.laws.contains then throw s!"the laws of {home} have no proof here"
  let args := inst ++ obs ++ ars ++ laws ++ ((env.defHyps.lookup (home, d)).getD [])
  pure (if args.isEmpty then declName home d else s!"({declName home d}{String.join (args.map (" " ++ ·))})")

/-- The proof that a mediating arrow of the declaration being read commutes: one of the
admissions certified for it. -/
partial def admitted (env : SEnv) : Except String String :=
  if env.owed.isEmpty then throw "a mediating arrow with no admission"
  else pure s!"(by first{String.join (env.owed.map fun o => s!" | exact {o}")})"

end

/-! ## Declarations -/

/-- The sketch and those it extends. -/
def sketchFamily (c : Checked) (sk : Sketch) : List Name :=
  go 64 sk
where
  go : Nat → Sketch → List Name
    | n + 1, s => match s.parent.bind c.sketch? with
      | some p => s.name :: go n p
      | none => [s.name]
    | 0, s => [s.name]

/-- The binders of a sketch: its object symbols, arrow symbols and laws, and the environment they
make, with what is `known` of the definitions read so far. -/
def sketchEnv (c : Checked) (sk : Sketch) (before : Nat) (known : SEnv := { c, sk }) : Except String (SEnv × List String) := do
  let env0 : SEnv := { c, sk, obs := sk.obs.map fun o => (o, ident "ob" o), ars := sk.ars.map fun (s, _) => (s, ident "ar" s) }
  -- what is known of the definitions read so far: a symbol's type may use one
  let env0 := { env0 with sdatas := sketchDatas c sk, defHyps := known.defHyps, defLaws := known.defLaws, defArs := known.defArs }
  let obBinders := sk.obs.map fun o => s!"({ident "ob" o} : Type)"
  -- A symbol whose type uses a definition of the sketch not yet read is declared after what is
  -- read here, which cannot use it: not a binder, and no reading.
  let family := sketchFamily c sk
  let later := sk.ars.filter fun (_, a, b) => (Site.defRefs [⟨sk.name, .ty a⟩, ⟨sk.name, .ty b⟩]).any fun r =>
    family.contains r.1 && (known.defArs.lookup r).isNone
  let bound := sk.ars.filter fun (s, _) => !later.any (·.1 == s)
  let env0 := { env0 with ars := env0.ars.filter fun (s, _) => bound.any (·.1 == s) }
  let arBinders ← bound.mapM fun (s, a, b) => do pure s!"({ident "ar" s} : {← sob env0 a} → {← sob env0 b})"
  -- the laws stated before the declaration only, as the prover has them: each read with those
  -- before it
  let mut env := env0
  let mut lawBinders : List String := []
  for l in sk.laws.filter (·.seq < before) do
    if !l.vars.isEmpty then throw s!"the law {l.name} has object variables"
    lawBinders := lawBinders ++ [s!"({ident "law" l.name} : {← sarr env none l.lhs} = {← sarr env none l.rhs})"]
    env := { env with laws := env.laws ++ [ident "law" l.name] }
  pure (env, obBinders ++ arBinders ++ lawBinders)

/-- Whether a constructor's domain is the unit, through records of one field: it has no leaf. -/
partial def domUnit (isSelf : Ty → Bool) (a : Ty) : Bool :=
  !isSelf a && match a with
    | .row .record [] => true
    | .row .record [(_, b)] => domUnit isSelf b
    | _ => false

partial def domFoldAt {α : Type} [Inhabited α] (isSelf : Ty → Bool) (pair : α → α → α)
    (leaf : String → Ty → Bool → α) (a : Ty) (pre : String) : α :=
  if isSelf a then leaf pre a true else
  match a with
  | .row .record [(_, b)] => domFoldAt isSelf pair leaf b pre
  | .row .record ((_, b) :: rest@(_ :: _)) =>
    pair (domFoldAt isSelf pair leaf b (pre ++ "l")) (domFoldAt isSelf pair leaf (.row .record rest) (pre ++ "r"))
  | _ => leaf pre a false

/-- A fold over the leaves of a constructor's domain as the prover's recipe reads them (Emit's
`Shape.leaves`): a record field by field, nested to the right, a field that is itself a record
read the same way, a record of one field as that field; each leaf by its path (`v`, then `l` or
`r` at each pair), its object and whether it is the data type itself. A domain that is the unit
has no leaf. -/
def domFold {α : Type} [Inhabited α] (isSelf : Ty → Bool) (dom : Ty) (unit : α) (pair : α → α → α)
    (leaf : String → Ty → Bool → α) : α :=
  if domUnit isSelf dom then unit else domFoldAt isSelf pair leaf dom "v"

/-- The leaves of a constructor's domain: the arguments of the constructor in the Lean inductive,
and the leaves of its scope. -/
partial def domLeaves (isSelf : Ty → Bool) (dom : Ty) : List (String × Ty × Bool) :=
  domFold isSelf dom [] (· ++ ·) fun x a s => [(x, a, s)]

/-- The leaf at the path `x` of the point `p` of a domain. -/
def leafOf (p x : String) : String :=
  p ++ String.join ((x.toList.drop 1).map fun c => if c == 'l' then ".1" else ".2")

/-- The components of a leaf whose object is a product, as the prover gives each a symbol (the
leaf's name, then `1` or `2` at each pair), with its projection from the leaf. -/
partial def prodParts (a : Ty) (leaf proj : String) : List (String × String) :=
  match a with
  | .row .record [(_, b)] => prodParts b leaf proj
  | .row .record ((_, b) :: rest@(_ :: _)) =>
    prodParts b (leaf ++ "1") (proj ++ ".1") ++ prodParts (.row .record rest) (leaf ++ "2") (proj ++ ".2")
  | _ => [(leaf, proj)]

/-- Whether a leaf holds the data type `t` inside another object (a nested occurrence). -/
def nestedIn (t : Name) (a : Ty) : Bool :=
  let isSelf : Ty → Bool
    | .app u _ => u == t
    | _ => false
  !isSelf a && (a.sites (· == .ob)).any fun s => (s.ty?.map isSelf).getD false

/-- The constructors whose one leaf holds the data type nested, by egglog's name of the
constructor: the lemma of the fold's computation after them, which is not by the definitions. -/
def nestedComps (c : Checked) : List (String × String) :=
  folds ++ maps
where
  folds := c.datas.flatMap fun d => d.ctors.filterMap fun (k, dom) =>
    let isSelf : Ty → Bool
      | .app u _ => u == d.name
      | _ => false
    match domLeaves isSelf dom with
    | [(x, a, s)] => if x == "v" && !s && nestedIn d.name a then some (mangle k, identPath "Foldk" [d.name, k]) else none
    | _ => none
  maps := c.datas.flatMap fun d => if d.params.isEmpty then [] else d.ctors.filterMap fun (k, dom) =>
    let isSelf : Ty → Bool
      | .app u _ => u == d.name
      | _ => false
    match domLeaves isSelf dom with
    | [(x, a, s)] => if x == "v" && !s && nestedIn d.name a then some (mangle k, identPath "Mapk" [d.name, k]) else none
    | _ => none

/-- A data type: the inductive, its constructors taking the leaves of their domains; each
constructor as an arrow from its domain; the fold (in the empty context and in one); the cover by
the constructors; and induction as the prover's scopes pose it, over a source with a hole of the
data type (`R G` the source with `G` at the hole, `Rm G f` the arrow into the source that is `f`
at the hole and the identity elsewhere), the source itself being the empty hole. Induction is a
structural recursion, which Lean takes through nested inductives too. -/
def dataDecl (c : Checked) (d : PData) : Except String (List String) := do
  let env : SEnv := { c, sk := { name := "" }, vars := d.params.map fun x => (x, ident "var" x) }
  let pars := d.params.map (ident "var")
  let parBinders := String.join (pars.map fun x => s!" ({x} : Type)")
  let parArgs := String.join (pars.map (" " ++ ·))
  let self := s!"({dataName d.name}{parArgs})"
  let isSelf : Ty → Bool
    | .app t _ => t == d.name
    | _ => false
  let nested := nestedIn d.name
  let leafTy (a : Ty) (s : Bool) : Except String String := if s then pure self else sob env a
  -- each leaf of a constructor, by its path, and its argument's name
  let argNames (dom : Ty) : List (String × String) :=
    (domLeaves isSelf dom).zipIdx.map fun ((x, _, _), i) => (x, s!"a{i}")
  let argOf (dom : Ty) (x : String) : String := ((argNames dom).lookup x).getD "_"
  let ctorLines ← d.ctors.mapM fun (k, dom) => do
    let fs ← (domLeaves isSelf dom).mapM fun (_, a, s) => leafTy a s
    pure s!"  | {ident "k" k} : {String.join (fs.map (· ++ " → "))}{self}"
  let inductive_ := s!"inductive {dataName d.name}{parBinders} : Type where\n" ++ "\n".intercalate ctorLines
  let arrows ← d.ctors.mapM fun (k, dom) => do
    let ls := domLeaves isSelf dom
    pure s!"def {ctorName d.name k}{parBinders} : {← sob env dom} → {self} := fun {if ls.isEmpty then "_" else "p"} => {dataName d.name}.{ident "k" k}{String.join (ls.map fun (x, _, _) => " " ++ leafOf "p" x)}"
  -- the fold: one leg a constructor, from its domain with the carrier in place of the data type
  let legBinders ← d.ctors.mapM fun (k, dom) => do
    pure s!"({ident "leg" k} : {← sob env dom (some (d.name, "R"))} → R)"
  let foldArgs := parArgs ++ " R" ++ String.join (d.ctors.map fun (k, _) => " " ++ ident "leg" k)
  let ctorArrow (k : Name) := s!"({ctorName d.name k}{parArgs})"
  let point (dom : Ty) (leaf : String → String → Ty → Bool → String) : String :=
    domFold isSelf dom "()" (fun a b => s!"({a}, {b})") fun x a s => leaf x (argOf dom x) a s
  -- A leaf holding the data type inside another one (`List (Tree Y)`, one level deep): the fold
  -- there is a helper, mutual with the fold, folding each value of the data type inside; that it
  -- is the other data type's action at the fold is proved.
  let helperName (k : Name) (x : String) := identPath "FoldN" [d.name, k, x]
  let foldBinders := s!"{parBinders} (R : Type) {" ".intercalate legBinders}"
  let helpers ← d.ctors.mapM fun (k, dom) => (domLeaves isSelf dom).filterMapM fun (x, a, _) => do
    if !nested a then return none
    let .app t targs := a | throw s!"the data type {d.name} occurs inside a field of {k} that is not a data type"
    let some dt := c.datas.find? (·.name == t) | throw s!"no data type {t}"
    if targs.any nested then throw s!"the data type {d.name} nested more than one level in {k}"
    let σt := dt.params.zip targs
    let tSelf : Ty → Bool
      | .app u _ => u == t
      | _ => false
    let cases ← dt.ctors.mapM fun (kt, domt) => do
      let ls := domLeaves tSelf domt
      let ys := ls.zipIdx.map fun (_, i) => s!"b{i}"
      let vals ← (ls.zip ys).mapM fun ((_, b, st), y) => do
        if st then return s!"({helperName k x}{foldArgs} {y})"
        match b with
        | .var p => match σt.lookup p with
          | some arg => pure (if isSelf arg then s!"({foldName d.name}{foldArgs} {y})" else y)
          | none => throw s!"no parameter {p} of {t}"
        | _ => if nested (b.inst σt) || isSelf (b.inst σt) then throw s!"the data type {d.name} nested more than one level in {k}" else pure y
      pure s!"  | .{ident "k" kt}{String.join (ys.map (" " ++ ·))} => {dataName t}.{ident "k" kt}{String.join (vals.map (" " ++ ·))}"
    let src ← sob env a
    let tgt ← sob env a (some (d.name, "R"))
    let arrows ← targs.mapM fun b => if isSelf b then pure s!"({foldName d.name}{foldArgs})" else do pure s!"(Idn {← sob env b})"
    let srcs ← targs.mapM (sob env)
    let tgts ← targs.mapM (sob env · (some (d.name, "R")))
    let mapT := s!"({ident "Map" t}{String.join ((srcs ++ tgts ++ arrows).map (" " ++ ·))})"
    let defn := s!"def {helperName k x}{foldBinders} : {src} → {tgt}\n" ++ "\n".intercalate cases
    let eq := s!"theorem {identPath "FoldNeq" [d.name, k, x]}{foldBinders} :\n    {helperName k x}{foldArgs} = {mapT} := by\n" ++
      s!"  funext t; induction t <;> simp_all [{helperName k x}, {ident "Map" t}, Idn]"
    pure (some (k, x, src, defn, eq, mapT))
  let helpers := helpers.flatten
  -- A leaf holding a parameter in another data type: the fold moves it by that one's action at
  -- identities, as the prover's computation rule does, so that the rule holds by the definitions.
  let rec idAction (a : Ty) (fuel : Nat) : Except String String := do
    match fuel, a with
    | 0, _ => throw "a field nested too deep"
    | fuel + 1, .app t targs =>
      if !a.hasVar then return s!"(Idn {← sob env a})"
      let ts ← targs.mapM (sob env)
      let arrows ← targs.mapM fun b => idAction b fuel
      pure s!"({ident "Map" t}{String.join ((ts ++ ts ++ arrows).map (" " ++ ·))})"
    | _, b => do pure s!"(Idn {← sob env b})"
  let underIds ← d.ctors.mapM fun (_, dom) => (domLeaves isSelf dom).filterMapM fun (x, a, s) => do
    if s || nested a || !a.hasVar then return none
    match a with
    | .app .. => pure (some (x, ← idAction a 8))
    | _ => pure none
  let foldCases := (d.ctors.zip underIds).map fun ((k, dom), ids) =>
    let val := point dom fun x ai a s =>
      if s then s!"({foldName d.name}{foldArgs} {ai})" else if nested a then s!"({helperName k x}{foldArgs} {ai})"
      else match ids.lookup x with
        | some m => s!"({m} {ai})"
        | none => ai
    s!"  | .{ident "k" k}{String.join ((argNames dom).map (" " ++ ·.2))} => {ident "leg" k} {val}"
  let fold := s!"def {foldName d.name}{foldBinders} : {self} → R\n" ++ "\n".intercalate foldCases
  let fold := if helpers.isEmpty then fold else
    "mutual\n" ++ "\n".intercalate (fold :: helpers.map (·.2.2.2.1)) ++ "\nend"
  -- the computation after a constructor whose one leaf is nested: the leg after the other data
  -- type's action at the fold
  let implicit (b : String) : String := "{" ++ ((b.toList.drop 1).dropLast |> String.ofList) ++ "}"
  let comps := helpers.filterMap fun (k, x, src, _, _, mapT) =>
    if x != "v" then none else some <|
    s!"theorem {identPath "Foldk" [d.name, k]}{String.join (pars.map fun p => s!" {implicit s!"({p} : Type)"}")} {"{"}R : Type{"}"} {" ".intercalate (legBinders.map implicit)} {"{"}G : Type{"}"} {"{"}v : G → {src}{"}"} :\n" ++
    s!"    App ({foldName d.name}{foldArgs}) (App {ctorArrow k} v) = App {ident "leg" k} (App {mapT} v) :=\n" ++
    s!"  funext fun z => congrArg {ident "leg" k} (congrFun ({identPath "FoldNeq" [d.name, k, x]}{foldArgs}) (v z))"
  let legInBinders ← d.ctors.mapM fun (k, dom) => do
    pure s!"({ident "leg" k} : E × {← sob env dom (some (d.name, "R"))} → R)"
  let foldIn := s!"def {foldInName d.name}{parBinders} (E R : Type) {" ".intercalate legInBinders} : E × {self} → R :=\n" ++
    s!"  fun p => {foldName d.name}{parArgs} R{String.join (d.ctors.map fun (k, _) => s!" (fun y => {ident "leg" k} (p.1, y))")} p.2"
  -- the cover: every value is a constructor applied
  let covList ← d.ctors.mapM fun (k, dom) => do pure s!"⟨{← sob env dom}, {ctorArrow k}⟩"
  let covCases := d.ctors.zipIdx.map fun ((k, dom), i) =>
    let hit := (List.range i).foldl (fun acc _ => s!"Or.inr ({acc})") s!"Or.inl (Exists.intro {point dom fun _ ai _ _ => ai} rfl)"
    s!"  | {ident "k" k}{String.join ((argNames dom).map (" " ++ ·.2))} => exact {hit}"
  let cov := s!"theorem {covName d.name}{parBinders} : Covers [{", ".intercalate covList}] := by\n  intro s\n  cases s with\n" ++
    "\n".intercalate covCases
  -- induction over a source with a hole, a scope per constructor as the prover poses it: over a
  -- stage, an arrow from it into each leaf, a hypothesis at each leaf that is the data type
  let scopes ← d.ctors.mapM fun (k, dom) => do
    let ls := domLeaves isSelf dom
    let ctor := ctorArrow k
    if ls.isEmpty then return s!"Comp (Rm Unit {ctor}) l = Comp (Rm Unit {ctor}) r"
    let binders ← ls.mapM fun (x, a, s) => do pure s!"({ident "leaf" x} : G → {← leafTy a s})"
    let ihs := (ls.filter (·.2.2)).map fun (x, _, _) =>
      s!"({ident "ih" x} : Comp (Rm G {ident "leaf" x}) l = Comp (Rm G {ident "leaf" x}) r)"
    let head := domFold isSelf dom "" (fun a b => s!"(Pair {a} {b})") fun x _ _ => ident "leaf" x
    let hd := s!"(Rm G (Comp {head} {ctor}))"
    pure s!"∀ (G : Type) {" ".intercalate (binders ++ ihs)}, Comp {hd} l = Comp {hd} r"
  let hBinders := String.join ((d.ctors.zip scopes).map fun ((k, _), ty) => s!"\n    ({ident "h" k} : {ty})")
  let hArgs := String.join (d.ctors.map fun (k, _) => " " ++ ident "h" k)
  let common := s!"{parBinders} {"{"}S C : Type{"}"} (R : Type → Type) (Rm : (G : Type) → (G → {self}) → R G → S)"
  let goName := ident "indgo" d.name
  let goCases := d.ctors.map fun (k, dom) =>
    let ls := domLeaves isSelf dom
    let xs := argNames dom
    if ls.isEmpty then s!"  | .{ident "k" k}, q => congrFun {ident "h" k} q" else
    let consts := xs.map fun (_, ai) => s!"(fun _ => {ai})"
    let ihs := (ls.filter (·.2.2)).map fun (x, _, _) =>
      s!"(funext fun q' => {goName}{parArgs} R Rm l r{hArgs} {argOf dom x} q')"
    s!"  | .{ident "k" k}{String.join (xs.map (" " ++ ·.2))}, q => congrFun ({ident "h" k} Unit{String.join ((consts ++ ihs).map (" " ++ ·))}) q"
  let go := s!"theorem {goName}{common} (l r : S → C){hBinders} :\n    ∀ (t : {self}) (q : R Unit), l (Rm Unit (fun _ => t) q) = r (Rm Unit (fun _ => t) q)\n" ++
    "\n".intercalate goCases
  let ind := s!"theorem {indName d.name}{common}\n    (split : ∀ p : S, ∃ (q : R Unit) (t : {self}), Rm Unit (fun _ => t) q = p) (l r : S → C){hBinders} :\n    l = r := by\n" ++
    s!"  funext p\n  obtain ⟨q, t, rfl⟩ := split p\n  exact {goName}{parArgs} R Rm l r{hArgs} t q"
  pure ([inductive_] ++ arrows ++ [fold, foldIn] ++ helpers.map (·.2.2.2.2.1) ++ comps ++ [cov, go, ind])


/-! ## The reading of egglog's terms

Not trusted: whatever it gives, Lean checks every step against the source's reading. -/

/-- How egglog's names read in one certificate: the constants of its theory (the sketch's symbols,
the statement's object variables, the stage and fields of a scope), the definitions and data types
of the program by their mangled names, and the proofs that admit a mediating arrow. -/
structure TEnv where
  p : EProof
  consts : List (String × String) := []
  /-- The file has free models: its equations into exponentials are its rules curried. -/
  structural : Bool := false
  /-- A definition by its egglog name: its Lean name and what follows its arguments (its laws). -/
  defs : List (String × String × List String) := []
  datas : List (String × Name) := []
  dataDecls : List PData := []
  ctors : List (String × Name × Name) := []
  /-- The number of constructors of each data type, by its Lean name. -/
  ctorCounts : List (Name × Nat) := []
  /-- The definitions into an exponential, which the prover writes uncurried. -/
  uncurried : List String := []
  /-- Each definition's arguments in the prover's terms that its Lean reading takes: those of its
  objects, then a mark for each arrow symbol of its sketch (it takes only those it reads). -/
  defMasks : List (String × Nat × List Bool) := []
  /-- A definition at a model in a context, by its egglog name: the definition's Lean name and the
  number of its object arguments. -/
  runAts : List (String × String × Nat) := []
  /-- The computations after a constructor that are lemmas, by the constructor's egglog name. -/
  nestedComps : List (String × String) := []
  coconeCerts : List String := []
  coneCerts : List String := []

/-- A shape's vertices and its edges by their ends' indices, from egglog's name for it. -/
def readShape (shape : String) : Option (Nat × List (Nat × Nat)) := do
  let parts := shape.splitOn "."
  let n ← parts.head?.bind String.toNat?
  let edges ← (parts.drop 1).mapM fun e => match e.splitOn "-" with
    | [a, b] => do pure (← a.toNat?, ← b.toNat?)
    | _ => none
  pure (n, edges)

/-- The shape and the index of a leg's or an injection's name: `Coleg.<shape>.<k>`. -/
def shapeIndex (rest : String) : Option (String × Nat) := do
  let parts := rest.splitOn "."
  let k ← parts.getLast?.bind String.toNat?
  pure (".".intercalate parts.dropLast, k)

def tuple (fs : List String) : String :=
  match fs.reverse with
  | [] => "()"
  | last :: before => before.foldl (fun acc f => s!"({f}, {acc})") last

def firstOf (proofs : List String) : String :=
  s!"(by first{String.join (proofs.map fun c => s!" | exact {c}")})"

/-- A term: its Lean reading, and whether it is an arrow at a stage (a function from the stage
beside its source) rather than of the base. -/
partial def etermL (env : TEnv) (s : SExp) : Except String (String × Bool) := do
  let some (f, args) := env.p.headArgs s | throw s!"not a term: {(env.p.expand s).show}"
  let ys ← args.mapM (etermL env)
  let xs := ys.map (·.1)
  let staged := ys.any (·.2)
  let lift (y : String × Bool) : String := if y.2 then y.1 else s!"(Lift {y.1})"
  let app (name : String) := if xs.isEmpty then name else s!"({name}{String.join (xs.map (" " ++ ·))})"
  let appL (name : String) := s!"({name}{String.join (ys.map (" " ++ lift ·))})"
  let base (t : String) : Except String (String × Bool) :=
    if staged then throw s!"{f} of an arrow at a stage has no reading" else pure (t, false)
  match f, ys with
  | "__hole__", [] => pure ("x", false)
  | "__holeS__", [] => pure ("x", true)
  | "One", [] => pure ("Unit", false)
  | "Bool", [] => pure ("Bool", false)
  | "Zero", [] => pure ("Empty", false)
  | "Prod", [a, b] => base s!"({a.1} × {b.1})"
  | "Sum", [a, b] => base s!"({a.1} ⊕ {b.1})"
  | "Exp", [a, b] => base s!"({a.1} → {b.1})"
  | "Lim", [d] => base s!"(Lim {d.1})"
  | "Colim", [d] => base s!"(Colim {d.1})"
  | "Id", [_] => base (app "Idn")
  | "Tru", [] => pure ("Tru", false)
  | "Fls", [] => pure ("Fls", false)
  | "Absurd", [] => pure ("Absurd", false)
  | "Fst", [_, _] | "Snd", [_, _] | "Bang", [_] | "Inl", [_, _] | "Inr", [_, _] | "Apply", [_, _] => base (app f)
  | "Comp", [_, _] => pure (if staged then (appL "CompS", true) else (app "Comp", false))
  | "Pair", [_, _] => pure (if staged then (appL "Pair", true) else (app "Pair", false))
  | "CaseBool", [_, _] => pure (if staged then (appL "CaseBC", true) else (app "CaseBool", false))
  | "CaseBC", [_, _] => pure (if staged then (appL "CaseBCS", true) else (app "CaseBC", false))
  | "Case", [_, _] => pure (if staged then (appL "CaseC", true) else (app "Case", false))
  | "CaseC", [_, _] => pure (if staged then (appL "CaseCS", true) else (app "CaseC", false))
  | "Curry", [g] => pure (if g.2 then (s!"(CurryIn {g.1})", true) else (app "Curry", false))
  | "App", [g, x] | "Ev", [g, x] =>
    if x.2 then throw s!"an arrow at a stage as the head of {f}"
    else pure (if g.2 then s!"(AppS {g.1} {x.1})" else app f, false)
  | "Ite", [_, _, _] => base (app "Ite")
  | "Split", [g, _] =>
    -- the form of the parts: a test into the Booleans, or into a sum of two
    let head (x : SExp) : Option (String × List SExp) := env.p.headArgs x
    let boolForm : Bool := match head (args.getD 1 default) with
      | some ("Sum", l0 :: _) => match head l0 with
        | some ("Lim", [d]) => match head d with
          | some (_, o :: _) => (head o).map (·.1) == some "Bool"
          | _ => false
        | _ => false
      | _ => false
    base s!"({if boolForm then "SplitBool" else "SplitSum"} {g.1})"
  | "At", [g, e] | "AtR", [g, e] =>
    if e.2 then throw s!"an arrow at a stage as the head of {f}"
    else
      let n := if f == "At" then "AtS" else "AtRS"
      pure (if g.2 then s!"({n}S {g.1} {e.1})" else s!"({n} {g.1} {e.1})", true)
  | "Wk", [p, g] =>
    if p.2 then throw "an arrow at a stage as the arrow of Wk"
    else pure (if g.2 then s!"(WkS {p.1} {g.1})" else s!"(WkB {p.1} {g.1})", true)
  | "Pre", [p, x] => base s!"(Comp {p.1} {x.1})"
  | _, _ =>
    if let some v := env.consts.lookup f then
      if xs.isEmpty then return (v, false)
    if f.startsWith "Dia." then
      let some (n, edges) := readShape (f.drop 4).toString | throw s!"the shape {f}"
      if xs.length != n + edges.length || n == 0 then throw s!"the diagram {f} at {xs.length} arguments"
      let vs := xs.take n
      let es := (edges.zip (xs.drop n)).map fun ((a, b), e) => s!"Edge.mk {a} {b} {e}"
      return ← base s!"(Dia.mk {vs.headD ""} [{", ".intercalate (vs.drop 1)}] [{", ".intercalate es}])"
    if f.startsWith "Coleg." || f.startsWith "Leg." then
      let isCo := f.startsWith "Coleg."
      let some (_, k) := shapeIndex (f.drop (if isCo then 6 else 4)).toString | throw s!"the leg {f}"
      let [d] := xs | throw s!"the leg {f} at {xs.length} arguments"
      return ← base s!"({if isCo then "Coleg" else "Leg"} {d} {k})"
    if f.startsWith "CoMedC." then
      let d :: _ :: legs := xs | throw s!"the mediating arrow {f}"
      return ← base s!"(CoMedC {d} {tuple legs} {firstOf env.coconeCerts})"
    if f.startsWith "CoMed." || f.startsWith "Med." then
      let isCo := f.startsWith "CoMed."
      let d :: legs := xs | throw s!"the mediating arrow {f}"
      let certs := if isCo then env.coconeCerts else env.coneCerts
      return ← base s!"({if isCo then "CoMed" else "Med"} {d} {tuple legs} {firstOf certs})"
    if let some d := env.datas.lookup f then return ← base (app (dataName d))
    if let some (d, c) := env.ctors.lookup f then return ← base (app (ctorName d c))
    -- An arrow constant at arguments some of which are arrows at a stage is at that stage: at
    -- each point of it, the constant at the arguments there. The binder is closed over: every
    -- argument's text is closed but for the hole of a congruence, `x`, another name.
    let pointwise (mk : List String → String) : String × Bool :=
      if staged then (s!"(fun l_q => {mk (ys.map fun y => if y.2 then s!"(Pt {y.1} (Prod.fst l_q))" else y.1)} (Prod.snd l_q))", true)
      else (mk xs, false)
    let applied (n : String) (as : List String) : String :=
      if as.isEmpty then n else s!"({n}{String.join (as.map (" " ++ ·))})"
    let dataOf (pre : String) : Option Name :=
      if f.startsWith pre then env.datas.lookup ("T." ++ (f.drop pre.length).toString) else none
    if let some d := dataOf "Fold." then return pointwise (applied (foldName d))
    if let some d := dataOf "FoldC." then return pointwise (applied (foldInName d))
    if let some d := dataOf "Map." then return pointwise (applied (ident "Map" d))
    if let some d := dataOf "MapC." then return pointwise (applied (ident "MapIn" d))
    if let some d := dataOf "UFold." then
      -- a fold into an exponential, uncurried, its legs uncurried: the fold of the curried legs
      let some dd := env.ctorCounts.lookup d | throw s!"the fold of {d}"
      let pars := xs.length - 2 - dd
      return pointwise fun as =>
        let (ps, rest) := as.splitAt pars
        match rest with
        | xp :: xb :: legs => s!"(Uncurry {applied (foldName d) (ps ++ [s!"({xp} → {xb})"] ++ legs.map fun g => s!"(Curry {g})")})"
        | _ => "(no reading)"
    if let some (n, extra) := env.defs.lookup f then
      let keep (as : List String) : List String := match env.defMasks.lookup f with
        | some (nObs, mask) =>
          if as.length != nObs + mask.length then as
          else as.take nObs ++ ((as.drop nObs).zip mask).filterMap fun (x, k) => if k then some x else none
        | none => as
      return pointwise fun as =>
        let t := applied n (keep as ++ extra)
        if env.uncurried.contains f then s!"(Uncurry {t})" else t
    if let some (n, objs) := env.runAts.lookup f then
      -- a definition at a model in a context: from the pair of the context and its source, the
      -- definition at the images at the context's point
      return pointwise fun as =>
        let (obs, ars) := (as.drop 1).splitAt objs
        s!"(fun l_r => {applied n (obs ++ ars.map fun g => s!"(Pt {g} (Prod.fst l_r))")} (Prod.snd l_r))"
    throw s!"no reading of {f}"

/-- A term of the base, or any term where its stage does not matter. -/
def eterm (env : TEnv) (s : SExp) : Except String String := (·.1) <$> etermL env s

/-- The term with each part printed as `target` replaced, and how many were. -/
partial def replaceTerm (target : String) (by_ : SExp) (s : SExp) : SExp × Nat :=
  if s.show == target then (by_, 1) else
  match s with
  | .list q xs =>
    let ys := xs.map (replaceTerm target by_)
    (.list q (ys.map (·.1)), (ys.map (·.2)).foldl (· + ·) 0)
  | s => (s, 0)

/-- Whether a term is an arrow at a stage. -/
def staged (env : TEnv) (s : SExp) : Except String Bool := (·.2) <$> etermL env s

/-- The term at a stage when `at` is: a base arrow lifted. -/
def atLevel (env : TEnv) (lv : Bool) (s : SExp) : Except String String := do
  let (t, l) ← etermL env s
  pure (if lv && !l then s!"(Lift {t})" else t)

/-- What a fact of the theory means, when it means anything: a cover, or that a cone or a cocone
commutes. A typing, purity or demand fact has no meaning, and no step may rest on one. -/
def efact (env : TEnv) (s : SExp) : Except String String := do
  let some (f, args) := env.p.headArgs s | throw "not a fact"
  let xs ← args.mapM (eterm env)
  let covers (S : String) (ks : List String) :=
    s!"(Covers (S := {S}) [{", ".intercalate (ks.map fun k => s!"⟨_, {k}⟩")}])"
  match f, xs with
  | "SCov", [S, i, j] => pure (covers S [i, j])
  | "UCov", [S, i] => pure (covers S [i])
  | _, S :: ks =>
    if f.startsWith "Cov." then pure (covers S ks)
    else if f.startsWith "CoconeC." then
      -- in a context: the context's object, then the legs from the pair of it and each vertex
      match ks with
      | _ :: legs@(_ :: _) => pure s!"(CoconeCP {S} {tuple legs})"
      | _ => throw "a cocone in a context of no legs"
    else if f.startsWith "Cocone." then
      match ks with
      | [] => throw "a cocone of no diagram"
      | legs => pure s!"(CoconeP {S} {tuple legs})"
    else if f.startsWith "Cone." then pure s!"(ConeP {S} {tuple ks})"
    else throw s!"the fact {f} has no meaning"
  | _, _ => throw s!"the fact {f} has no meaning"

/-! ## Steps -/

/-- What a step may rest on besides the lemmas: the hypotheses of the scope (each a Lean proof of
an equation of arrows, by the field it is at), and the theorems certified before it, by the name
of their rule. -/
structure Assumptions where
  /-- The scope's hypothesis at each field that is the data type: its Lean name, and the stage. -/
  ihs : List (String × String) := []
  stage : Option String := none
  /-- A theorem's rule: its Lean proof with the arguments it takes from a step's substitution
  (the statement's object variables, the sketch's symbols), and the target of its statement
  (into an exponential, the rule is of the uncurried arrows). -/
  theorems : List (String × String × List (String × Option String) × Ty) := []
  /-- The number of constructors of each data type, by its egglog name. -/
  ctorCounts : List (String × Nat) := []

/-- The kinds of a premise: an equation, a fact that means something, or bookkeeping. -/
def isBookkeeping (f : String) : Bool :=
  ["Ty", "Pure", "Goal", "Ask", "Var", "NeedCov", "Sub", "Stmt", "Proved", "Tick", "Root"].contains f

/-- The facts that mean something: covers, and that a cone or a cocone commutes. -/
def isFactHead (f : String) : Bool :=
  f == "SCov" || f == "UCov" || f.startsWith "Cov." || f.startsWith "Cocone." || f.startsWith "CoconeC." || f.startsWith "Cone."

def isObHead (f : String) : Bool :=
  ["One", "Bool", "Prod", "Sum", "Exp", "Zero", "Lim", "Colim"].contains f || f.startsWith "T." || f.startsWith "O." || f.startsWith "G." || f.startsWith "V."

/-- A rule of the prelude: its lemma, the variable its union starts from, and the premises the
lemma takes, by position. -/
def preludeRules : List (String × String × List Nat) :=
  let rw (n : String) := (n, "m0", [0])
  ["ev", "id", "comp", "fst", "snd", "pair-fusion", "ite-true", "ite-false", "ite-same", "ite-eta", "ite-fusion",
    "ite-pair-l", "ite-pair-r", "ite-ite", "ite-then", "ite-else", "caseBool-true", "caseBool-false", "case-inl",
    "case-inr", "caseC-inl", "caseC-inr", "beta"].map rw
  ++ [("pair-reflection", "v", [1]), ("pair-eta", "v", []), ("unit", "u", []), ("caseBC", "t", [0]),
      ("ext", "l", [2]), ("exp", "l", [2]), ("legs", "l", [2, 3]), ("epi", "l", [2, 4]), ("case", "l", [2, 5, 6]),
      ("epi-sub", "l", [2, 3]), ("case-sub", "l", [2, 3, 4])]

/-- The rules of the prelude whose conclusion is a cover. -/
def coverRules : List (String × List Nat) :=
  [("cov-sum", []), ("cov-bool", []), ("cov-sum-left", [1]), ("cov-sum-right", [1]), ("cov-epi-left", [1]),
   ("cov-epi-right", [1])]

/-- The rules of the prelude that hold by the definitions at a stage too, each with the variable
of the term it matched (`@` for a rewrite's). -/
def stagedRules : List (String × String) :=
  ["ev", "id", "comp", "fst", "snd", "pair-fusion", "caseBool-true", "caseBool-false", "case-inl", "case-inr",
    "caseC-inl", "caseC-inr", "beta", "wk-comp", "wk-pair", "wk-case", "wk-caseBC", "wk-caseC", "wk-curry",
    "wk-apply", "wk-caseBool", "wk-id", "wk-fst", "wk-snd", "wk-bang", "wk-tru", "wk-fls", "wk-inl", "wk-inr"].map (·, "@")
  ++ [("caseBC", "t"), ("at", "t"), ("atR", "t"), ("wk-at", "w"), ("wk-atR", "w"), ("pre-id", "t"), ("pre-fst", "t"),
      ("pre-snd", "t"), ("pre-leg", "t"), ("pre-assoc", "t"), ("pre-pair", "t"), ("pre-ite", "t"), ("at-beta", "t"),
      ("at-closed", "t"), ("at-closed-id", "t"), ("unit", "u")]

/-- Rules that hold by the definitions: a definition unfolded, a fold or a map after a constructor. -/
def unfolds (name : String) : Bool :=
  name.startsWith "def-" || name.startsWith "D." || name.startsWith "Fold." || name.startsWith "UFold." ||
    name.startsWith "run-" || name.startsWith "wk-" ||
false

structure TState where
  named : Std.HashMap String String := {}
  /-- The admitted statements the steps rest on, by their hypotheses' names. -/
  hyps : List String := []
  lines : Array String := #[]
  steps : Nat := 0
  rules : Std.HashSet String := {}

abbrev TM := StateT TState (Except String)

def substOf (p : EProof) (s : SExp) : List (String × SExp) :=
  match p.resolve s with
  | .list _ (.atom _ "substitution" :: entries) => entries.filterMap fun e =>
    match p.resolve e with
    | .list _ [.atom _ v, t] => some (v, t)
    | _ => none
  | _ => []

def premisesOf (p : EProof) (s : SExp) : List SExp :=
  match p.resolve s with
  | .list _ (.atom _ "premises" :: ps) => ps
  | _ => []

/-- The proposition a proof proves. -/
def EProof.prop (p : EProof) (s : SExp) : Option (SExp × SExp) :=
  match p.resolve s with
  | .list _ (_ :: eq :: _) =>
    match p.resolve eq with
    | .list _ [.atom _ "=", a, b] => some (a, b)
    | _ => none
  | _ => none

/-- A named argument of a lemma of the library, by a variable of a step's substitution: a name
of letters, digits, `-` and `_` only (anything else is refused), which selects a parameter of the
lemma or is an error in Lean. -/
def namedArg (n v : String) : String := s!"({q n} := {v})"

def safeKey (n : String) : Bool := !n.isEmpty && n.all fun c => (c.toNat < 128 && c.isAlphanum) || c == '-' || c == '_'

/-- Whether an equation is at a stage: either side is. -/
def levelOf (env : TEnv) (a b : SExp) : Except String Bool := do
  pure ((← staged env a) || (← staged env b))

/-- The head a theorem's rule matched, from its variables: a variable, or a pair of heads. -/
def headFrom (σ : List (String × String)) (pre : String) : Option String :=
  go 32 pre
where
  go : Nat → String → Option String
    | 0, _ => none
    | n + 1, pre => match σ.lookup pre with
      | some v => some v
      | none => do pure s!"(Pair {← go n (pre ++ "l")} {← go n (pre ++ "r")})"

mutual

/-- A proof of an equation of arrows, as a Lean term. -/
partial def proof (env : TEnv) (hyps : Assumptions) (s : SExp) : TM String := do
  match s with
  | .atom _ n =>
    if let some h := (← get).named.get? n then return h
    let some body := env.p.lets.get? n | throw s!"no proof {n}"
    let some (a, b) := env.p.prop body | throw s!"the proof {n} proves no equation"
    let t ← proofBody env hyps body
    let ty ← propType env a b
    -- a shared step by a name of ours: egglog's never reaches Lean
    let h := s!"l_step_{(← get).named.size}"
    modify fun st => { st with named := st.named.insert n h, lines := st.lines.push s!"  have {h} : {ty} := {t}" }
    return h
  | _ => proofBody env hyps s

partial def propType (env : TEnv) (a b : SExp) : TM String := do
  match env.p.headArgs a with
  | some (f, _) =>
    if isBookkeeping f then throw s!"a step rests on the fact {(env.p.expand a).show}, which means nothing in Lean"
    if isFactHead f then
      return ← liftM (efact env a)
    if isObHead f then
      if env.p.same a b then return "True"
      throw s!"an equation of objects: {(env.p.expand a).show} = {(env.p.expand b).show}"
    let lv := (← liftM (staged env a)) || (← liftM (staged env b))
    pure s!"{← liftM (atLevel env lv a)} = {← liftM (atLevel env lv b)}"
  | none => throw "not a proposition"
where
  liftM {α : Type} (x : Except String α) : TM α := match x with
    | .ok v => pure v
    | .error e => throw e

/-- A proof at the level asked: of the base equation lifted to a stage when asked; never down. -/
partial def coerce (env : TEnv) (hyps : Assumptions) (s : SExp) (want : Bool) : TM String := do
  let lift {α : Type} (x : Except String α) : TM α := match x with
    | .ok v => pure v
    | .error e => throw e
  let some (a, b) := env.p.prop (env.p.resolve s) | throw "a proof of no proposition"
  if let some (f, _) := env.p.headArgs a then
    if isBookkeeping f || isObHead f || isFactHead f then
      return ← proof env hyps s
  let have_ ← lift (levelOf env a b)
  if have_ == want then proof env hyps s
  else if want then
    pure s!"(congrArg Lift {← proof env hyps s} : {← lift (atLevel env true a)} = {← lift (atLevel env true b)})"
  else throw s!"an equation at a stage used between arrows of the base: {(env.p.expand a).show.take 200}"

partial def proofBody (env : TEnv) (hyps : Assumptions) (s : SExp) : TM String := do
  let lift {α : Type} (x : Except String α) : TM α := match x with
    | .ok v => pure v
    | .error e => throw e
  let some (a, b) := env.p.prop s | throw s!"a proof of no proposition: {(env.p.expand s).show.take 200}"
  let some (kind, args) := env.p.headArgs s | throw "not a proof"
  -- a fact that means something: a cover or a commuting cone
  if let some (f, _) := env.p.headArgs a then
    if isFactHead f then
      return ← factProof env hyps s kind args a
    if isObHead f then
      if env.p.same a b then return "True.intro"
      throw s!"an equation of objects: {(env.p.expand a).show}"
  modify fun st => { st with steps := st.steps + 1 }
  match kind, args with
  | "Fiat", _ =>
    if env.p.same a b then return s!"(Eq.refl {← lift (eterm env a)})"
    -- the scope's hypothesis at the generic element of its source
    let some g := hyps.stage | throw s!"an equation by fiat outside a scope: {(env.p.expand a).show}"
    let facts := hyps.ihs.flatMap fun (_, ih) =>
      let at_ := s!"(congrArg (fun k => App k (Idn {g})) {ih})"
      [at_, s!"{at_}.symm"]
    if facts.isEmpty then throw "an equation by fiat in a scope with no hypothesis"
    return s!"({firstOf facts} : {← lift (eterm env a)} = {← lift (eterm env b)})"
  | "Trans", [_, p1, p2] =>
    let lv ← lift (levelOf env a b)
    return s!"(Eq.trans {← coerce env hyps p1 lv} {← coerce env hyps p2 lv})"
  | "Sym", [_, p1] => return s!"(Eq.symm {← proof env hyps p1})"
  | "Congr", [_, p1, p2, .num _ i] =>
    let some (_, fterm) := env.p.prop (env.p.resolve p1) | throw "congruence of no equation"
    let some (ci, c2) := env.p.prop (env.p.resolve p2) | throw "congruence by no equation"
    let some (f, fargs) := env.p.headArgs fterm | throw "congruence in no term"
    if i ≥ fargs.length then throw "congruence at no child"
    let child := fargs.getD i default
    if let some (cf, _) := env.p.headArgs child then
      if isObHead cf then throw s!"congruence at an object: {(env.p.expand child).show}"
    -- the context with a hole at the child, at the stage of the child's equation
    let h ← lift (levelOf env ci c2)
    let holed := SExp.list default (.atom default f :: fargs.set i (.atom default (if h then "__holeS__" else "__hole__")))
    let (motive, m) ← lift (etermL env holed)
    let t ← lift (levelOf env a b)
    if m && !t then throw "a congruence at a stage concludes an equation of the base"
    let cong := s!"(Lawvere.Cert.R.congrAt {← proof env hyps p2} (fun x => {motive}))"
    let cong ← if t && !m then do
        pure s!"(congrArg Lift {cong} : {← lift (atLevel env true fterm)} = {← lift (atLevel env true b)})"
      else pure cong
    return s!"(Eq.trans {← coerce env hyps p1 t} {cong})"
  | "Rule", _ :: nm :: rest =>
    if env.p.same a b then return s!"(Eq.refl {← lift (eterm env a)})"
    let name ← match env.p.resolve nm with
      | .list _ [.atom _ "name", .str _ n] => pure n
      | _ => throw "a rule with no name"
    let ps := match rest with
      | p :: _ => premisesOf env.p p
      | [] => []
    let σ := match rest with
      | [_, sb] => substOf env.p sb
      | _ => []
    if σ.any fun (v, _) => !(v.startsWith "@rewrite_var") && !safeKey v then throw s!"the rule {name} binds a variable that is not a name"
    modify fun st => { st with rules := st.rules.insert name }
    ruleStep env hyps name a b ps σ
  | k, _ => throw s!"the proof step {k} is not read"

/-- A proof of a fact that means something. -/
partial def factProof (env : TEnv) (hyps : Assumptions) (_s : SExp) (kind : String) (args : List SExp) (a : SExp) :
    TM String := do
  let lift {α : Type} (x : Except String α) : TM α := match x with
    | .ok v => pure v
    | .error e => throw e
  let some (f, _) := env.p.headArgs a | throw "not a fact"
  if f.startsWith "Cocone." || f.startsWith "CoconeC." || f.startsWith "Cone." then
    -- the ground fact of an admitted mediating arrow: proved where its definition was admitted
    let certs := if f.startsWith "Cone." then env.coneCerts else env.coconeCerts
    if certs.isEmpty then throw s!"the fact {f} with no certificate of an admission"
    return s!"({firstOf certs} : {← lift (efact env a)})"
  match kind, args with
  | "Rule", _ :: nm :: rest =>
    let name ← match env.p.resolve nm with
      | .list _ [.atom _ "name", .str _ n] => pure n
      | _ => throw "a rule with no name"
    let ps := match rest with
      | p :: _ => premisesOf env.p p
      | [] => []
    let σs : List (String × SExp) := match rest with
      | [_, sb] => substOf env.p sb
      | _ => []
    if σs.any fun (v, _) => !(v.startsWith "@rewrite_var") && !safeKey v then throw s!"the rule {name} binds a variable that is not a name"
    let σ ← σs.mapM fun (v, t) => do pure (v, ← lift (eterm env t))
    modify fun st => { st with rules := st.rules.insert name }
    let ty ← lift (efact env a)
    if let some idx := coverRules.lookup name then
      let hs ← idx.mapM fun i => do pure (namedArg s!"h{i}" (← proof env hyps (ps.getD i default)))
      let vs := σ.filter (!·.1.startsWith "@") |>.map fun (v, t) => namedArg v t
      return s!"(Lawvere.Cert.R.{q name} {" ".intercalate (vs ++ hs)} : {ty})"
    if name.startsWith "cov-" then
      let rest := (name.drop 4).toString
      if rest.endsWith "-left" || rest.endsWith "-right" then
        let side := if rest.endsWith "-left" then "left" else "right"
        let other := if side == "left" then "b" else "a"
        let some o := σ.lookup other | throw s!"the rule {name} with no {other}"
        return s!"(Lawvere.Cert.R.covers_{side} {o} {← proof env hyps (ps.getD 1 default)} : {ty})"
      if let some d := env.datas.lookup ("T." ++ rest) then
        let pars := match env.p.headArgs (ps.headD default) with
          | _ => ""
        let _ := pars
        return s!"(by first | exact {covName d} _ | exact {covName d} : {ty})"
    if name == "split-bool-cover" || name == "split-sum-cover" then
      let some f := σ.lookup "f" | throw s!"{name} of no arrow"
      return s!"(Lawvere.Cert.R.{q name} {f} : {ty})"
    if name.endsWith "-colim-cover" then
      let shapeName := String.ofList (name.toList.take (name.length - "-colim-cover".length))
      -- the sink is the injection the fact names; the diagram, the rule's
      let some d := σ.lookup "d" | throw s!"{name} of no diagram"
      let sinkOf (i : SExp) : Option Nat := match env.p.headArgs i with
        | some (g, _) => (shapeIndex ((g.splitOn "Coleg.").getLast?.getD "")).map fun (x : String × Nat) => x.2
        | none => none
      match env.p.headArgs a with
      | some (_, [_, i, j]) =>
        let (some k, some k') := (sinkOf i, sinkOf j) | throw s!"{name} names no injection"
        let some (n, es) := readShape shapeName | throw s!"the shape of {name}"
        let skel := ", ".intercalate (es.map fun (x, y) => s!"({x}, {y})")
        return s!"(Lawvere.Cert.R.«colim-cover» {d} [{k}, {k'}] {n} rfl [{skel}] rfl [{k}, {k'}] rfl (by decide) : {ty})"
      | _ => pure ()
      let k := match env.p.headArgs a with
        | some (_, [_, i]) => sinkOf i
        | _ => none
      let some k := k | throw s!"{name} names no injection"
      let some (n, es) := readShape shapeName | throw s!"the shape of {name}"
      let skel := ", ".intercalate (es.map fun (x, y) => s!"({x}, {y})")
      return s!"(Lawvere.Cert.R.«colim-cover» {d} [{k}] {n} rfl [{skel}] rfl [{k}] rfl (by decide) : {ty})"
    throw s!"the rule {name} gives a fact no lemma proves"
  | "Fiat", _ => throw s!"the fact {f} by fiat"
  | k, _ => throw s!"the proof step {k} of a fact"

/-- A step by a named rule at its substitution. -/
partial def ruleStep (env : TEnv) (hyps : Assumptions) (name : String) (a b : SExp) (ps : List SExp)
    (σs : List (String × SExp)) : TM String := do
  let lift {α : Type} (x : Except String α) : TM α := match x with
    | .ok v => pure v
    | .error e => throw e
  -- a model matched whole (a law at a lawful model, a homomorphism's ends) is no arrow: what a step
  -- reads of it is its images, which the substitution has too
  let isModel (t : SExp) : Bool := match env.p.headArgs t with
    | some (f, _) => f.startsWith "Mod." || f.startsWith "Red."
    | none => false
  let σs := σs.filter fun (_, t) => !isModel t
  let σL ← σs.mapM fun (v, t) => do pure (v, ← lift (etermL env t))
  let σ := σL.map fun (v, t) => (v, t.1)
  let lv ← lift (levelOf env a b)
  let atStage := σL.any (·.2.2)
  let goal := s!"{← lift (atLevel env lv a)} = {← lift (atLevel env lv b)}"
  -- the union starts from the term the variable `left` stands for
  let orient (left : Option SExp) (t : String) : TM String := do
    match left with
    | some l =>
      if env.p.same a l then pure s!"({t} : {goal})"
      else if env.p.same b l then pure s!"(Eq.symm {t} : {goal})"
      else throw s!"the rule {name} concludes an equation its union does not start"
    | none => pure s!"({firstOf [t, s!"(Eq.symm {t})"]} : {goal})"
  let matched := σs.find? (·.1.startsWith "@rewrite_var") |>.map (·.2)
  let prem (i : Nat) : TM String := do
    let some p := ps[i]? | throw s!"the rule {name} has no premise {i}"
    proof env hyps p
  -- A step by the definitions: the term the rule matched (its premise 0, or the variable itself),
  -- the rule's two sides then equal by unfolding, at the stage of the step.
  let unfoldStep (bind : SExp) (premise : Bool) : TM String := do
    let other := if env.p.same a bind then b else a
    let (lhs, h0) ← if premise then do
        let some p0 := ps[0]? | throw s!"the rule {name} has no premise"
        let some (_, lhs) := env.p.prop (env.p.resolve p0) | throw s!"the rule {name} matched no term"
        pure (lhs, ← coerce env hyps p0 lv)
      else pure (bind, s!"(Eq.refl {← lift (atLevel env lv bind)})")
    -- A later premise that is an equation of arrows binds a part of the matched term (as `x` to
    -- `Pair u v` in `pre-pair`): the matched term with that part replaced, by congruence.
    let mut l := env.p.expand lhs
    let mut h := h0
    for pk in ps.drop 1 do
      let some (x, y) := env.p.prop (env.p.resolve pk) | continue
      let some (xf, _) := env.p.headArgs x | continue
      if isBookkeeping xf || isObHead xf then continue
      let hx ← lift (levelOf env x y)
      let hole := SExp.atom default (if hx then "__holeS__" else "__hole__")
      let (holed, n) := replaceTerm (env.p.expand x).show hole l
      if n == 0 then continue
      let (motive, m) ← lift (etermL env holed)
      if m && !lv then throw s!"the rule {name}: a part at a stage of a term of the base"
      let cong := s!"(Lawvere.Cert.R.congrAt {← proof env hyps pk} (fun x => {motive}))"
      h := s!"(Eq.trans {h} {if lv && !m then s!"(congrArg Lift {cong})" else cong})"
      l := (replaceTerm hole.show (env.p.expand y) holed).1
    -- by the definitions; after a constructor with a nested leaf, by the fold's computation there
    let comps := env.nestedComps.filter fun ((k, _) : String × String) => name.endsWith s!"-{k}"
    let e := if comps.isEmpty then "rfl"
      else s!"(by first | rfl{String.join (comps.map fun (_, n) => s!" | exact {n}")})"
    orient (some bind) s!"(Lawvere.Cert.R.unfold (L := {← lift (atLevel env lv l)}) (R := {← lift (atLevel env lv other)}) {h} {e})"
  -- A lemma `L = R` after a head, at the step's substitution (`args`, each with whether it is an
  -- arrow at a stage), `wrap` making the step's equation of it (its reverse, its uncurried form):
  -- at arrows of the base, the lemma; at arrows at a stage, the lemma at each point of the stage,
  -- after the head at that point.
  let afterHead (thm : String) (args : List (String × Bool)) (wrap : String → String) (head t p0 : String) : String :=
    let appl (as : List String) := if as.isEmpty then thm else s!"({thm}{String.join (as.map (" " ++ ·))})"
    if args.any (·.2) then
      let at_ := args.map fun (x, st) => if st then s!"(Pt {x} l_g)" else x
      s!"(Eq.trans {p0} (funext fun l_g => congrFun {wrap (appl at_)} ({head} l_g)))"
    else s!"(Lawvere.Cert.R.lemma {wrap (appl (args.map (·.1)))} {head} {t} {p0})"
  -- at a stage: the rules that hold by the definitions there, each from the term it matched
  if lv || atStage || (stagedRules.lookup name).isSome && (preludeRules.lookup name).isNone then
    if let some bv := stagedRules.lookup name then
      let bind := if bv == "@" then matched else σs.lookup bv
      let some bind := bind | throw s!"the rule {name} matched nothing"
      return ← unfoldStep bind (bv != "u")
  -- a rule of the prelude
  if let some (left, idx) := preludeRules.lookup name then
    let hs ← idx.mapM fun i => do pure (namedArg s!"h{i}" (← prem i))
    let vs := σ.filterMap fun (v, t) => if v.startsWith "@rewrite_var" then some (namedArg "m0" t)
      else if v.startsWith "@" then none else some (namedArg v t)
    let leftT := if left == "m0" then matched else σs.lookup left
    return ← orient leftT s!"(Lawvere.Cert.R.{q name} {" ".intercalate (vs ++ hs)})"
  -- the scope's hypothesis, as a rule
  if name.startsWith "IH-" then
    let core := (name.drop 3).toString
    let leaf := String.ofList (core.toList.dropLast.dropLast)
    let dir := if core.endsWith "-l" then "l" else "r"
    let some ih := hyps.ihs.lookup leaf | throw s!"the hypothesis {name} at a field with none"
    let thm := if dir == "l" then ih else s!"(Eq.symm {ih})"
    let some v := headFrom σ "v" | throw s!"the hypothesis {name} after no head"
    let some t := σ.lookup "t__" | throw s!"the hypothesis {name} matched nothing"
    return ← orient (σs.lookup "t__") s!"(Lawvere.Cert.R.lemma {thm} {v} {t} {← prem 0})"
  -- the action of a data type on arrows: fusion and identity, proved once for each data type;
  -- two actions over one value agree where their arrows agree at the stage's generic element;
  -- after a constructor, by the definitions
  if let some d := env.datas.find? fun (k, _) => name.startsWith s!"Map.{(k.drop 2).toString}-" then
    let (key, dn) := d
    let rule := (name.drop (key.length + 3)).toString
    let some dd := env.dataDecls.find? (·.name == dn) | throw s!"the rule {name} of no data type"
    let ps := dd.params.map mangle
    let at_ (suffix : String) : TM (List (String × Bool)) := ps.mapM fun x => do
      let some (t, st) := σL.lookup s!"x-{x}{suffix}" | throw s!"the rule {name} at no x-{x}{suffix}"
      pure (t, st)
    let rewrite (thm : String) (args : List (String × Bool)) : TM String := do
      let some v := σ.lookup "v" | throw s!"the rule {name} after no head"
      let some m := matched | throw s!"the rule {name} matched nothing"
      orient (some m) (afterHead thm args id v (← lift (eterm env m)) (← prem 0))
    if rule == "comp" then
      return ← rewrite (ident "Mapcomp" dn) ((← at_ "1") ++ (← at_ "2") ++ (← at_ "3") ++ (← at_ "-h") ++ (← at_ "-k"))
    if rule == "id" then return ← rewrite (ident "Mapid" dn) (← at_ "1")
    if rule == "arg-ext" then
      let get (k : String) : TM (String × Bool) := match σL.lookup k with
        | some x => pure x
        | none => throw s!"the rule {name} at no {k}"
      let (x, _) ← get s!"x-{ps.headD ""}1"
      let (y, _) ← get s!"x-{ps.headD ""}2"
      let arrowAt (k : String) : TM String := do
        let (f, st) ← get k
        pure (if st then s!"(Pt {f})" else s!"(fun _ => {f})")
      let (t1, _) ← get "t1"
      let (t2, _) ← get "t2"
      let some v := σ.lookup "v" | throw s!"the rule {name} after no head"
      return ← orient (σs.lookup "t1") s!"(Lawvere.Cert.R.«map-arg-ext» ({ident "Map" dn} {x} {y}) {← arrowAt "k1"} {← arrowAt "k2"} {v} {t1} {t2} {← prem 0} {← prem 1} {← prem 3})"
    if dd.ctors.any (mangle ·.1 == rule) then
      let some m := matched | throw s!"the rule {name} matched nothing"
      return ← unfoldStep m true
    throw s!"the rule {name} has no lemma"
  -- a theorem certified before, or a law; into an exponential, its rule is the uncurried equation
  let (base, rev) := if name.endsWith "-rev" then (String.ofList (name.toList.take (name.length - 4)), true) else (name, false)
  if let some (thm, params, tgt) := hyps.theorems.lookup base then
    -- an admitted statement's rule, or a theorem's certified under admitted ones: their
    -- hypotheses (the only names of kind `hyp`) become the certificate's
    let rests := (if thm.startsWith "l_hyp_" then [thm] else []) ++ params.filterMap fun (_, f) => f.filter (·.startsWith "l_hyp_")
    modify fun st => { st with hyps := (st.hyps ++ rests).eraseDups }
    let args ← params.mapM fun (schematic, fixed) => match σL.lookup schematic, fixed with
      | some t, _ => pure t
      | none, some f => pure (f, false)
      | none, none => throw s!"the rule {name} at no {schematic}"
    let wrap (th : String) : String :=
      let th := if tgt matches .exp .. && !env.structural then s!"(congrArg Uncurry {th})" else th
      if rev then s!"(Eq.symm {th})" else th
    let some head := headFrom σ "v" | throw s!"the rule {name} after no head"
    let some t := σ.lookup "t__" | throw s!"the rule {name} matched nothing"
    return ← orient (σs.lookup "t__") (afterHead thm args wrap head t (← prem 0))
  -- the cases of a data type
  if name.startsWith "cases-" && !name.endsWith "-demand" then
    let d := "T." ++ (name.drop 6).toString
    let some n := hyps.ctorCounts.lookup d | throw s!"the cases of {d}, not a data type"
    let some l := σ.lookup "l" | throw "cases of no side"
    let some r := σ.lookup "r" | throw "cases of no side"
    let cov ← prem 2
    let eqs ← ((List.range n).map (3 + n + ·)).mapM prem
    let agree := eqs.foldr (fun e acc => s!"(And.intro {e} {acc})") "True.intro"
    return ← orient (σs.lookup "l") s!"(Lawvere.Cert.R.cases {l} {r} {cov} {agree})"
  -- the split of a tested arrow: after a part's point of the source, the injection of that part
  if name == "split-bool-0" || name == "split-bool-1" || name == "split-sum-0" || name == "split-sum-1" then
    let some f := σ.lookup "f" | throw s!"{name} of no arrow"
    let some g := σ.lookup "g" | throw s!"{name} after no head"
    let some t := σ.lookup "s" | throw s!"{name} matched nothing"
    return ← orient (σs.lookup "s") s!"(Lawvere.Cert.R.{q name} {f} {g} {t} {← prem 0})"
  -- a rule of a diagram's shape
  if let some (shapeName, rule) := splitShapeRule name then
    let some (_, edges) := readShape shapeName | throw s!"the shape of {name}"
    let some d := σ.lookup "d" | throw s!"the rule {name} of no diagram"
    let edgeAt (k : Nat) : TM (String × String) := do
      let some (s', t') := edges[k]? | throw s!"no edge {k} in {shapeName}"
      let some e := σ.lookup s!"e{k}" | throw s!"no edge {k} in the substitution"
      let mem := (List.range k).foldl (fun acc _ => s!"(List.Mem.tail _ {acc})") "(List.Mem.head _)"
      pure (s!"(Edge.mk {s'} {t'} {e})", mem)
    match ruleIndex rule "coleg-edge-" with
    | some (k, suffix) =>
      let (e, mem) ← edgeAt k
      let some v := σ.lookup "v" | throw s!"{name} after no head"
      if suffix == "" || suffix == "-id" then
        let some y := σ.lookup "y" | throw s!"{name} matched nothing"
        return ← orient (σs.lookup "y") s!"(Lawvere.Cert.R.«coleg-edge» {d} {e} {mem} {v} {y} {← prem 0})"
      if suffix == "-rev" then
        let some x := σ.lookup "x" | throw s!"{name} matched nothing"
        return ← orient (σs.lookup "x") s!"(Lawvere.Cert.R.«coleg-edge-rev» {d} {e} {mem} {v} {x} {← prem 0})"
      throw s!"the rule {name}"
    | none => pure ()
    match ruleIndex rule "comed-coleg-" with
    | some (k, "") =>
      let legs := (List.range (σ.length)).filterMap fun i => σ.lookup s!"g{i}"
      let some v := σ.lookup "v" | throw s!"{name} after no head"
      let some t := σ.lookup "t" | throw s!"{name} matched nothing"
      let certs := firstOf env.coconeCerts
      return ← orient (σs.lookup "t") s!"(Lawvere.Cert.R.«comed-coleg» {d} {tuple legs} {certs} {k} {v} {t} {← prem 0})"
    | _ => pure ()
    match ruleIndex rule "comedC-coleg-" with
    | some (k, "") =>
      let legs := (List.range (σ.length)).filterMap fun i => σ.lookup s!"g{i}"
      let some e := σ.lookup "e" | throw s!"{name} at no point of the context"
      let some v := σ.lookup "v" | throw s!"{name} after no head"
      let some t := σ.lookup "t" | throw s!"{name} matched nothing"
      return ← orient (σs.lookup "t") s!"(Lawvere.Cert.R.«comedC-coleg» {d} {tuple legs} {firstOf env.coconeCerts} {k} {e} {v} {t} {← prem 0})"
    | _ => pure ()
    match ruleIndex rule "med-leg-" with
    | some (k, "") =>
      let legs := (List.range (σ.length)).filterMap fun i => σ.lookup s!"g{i}"
      let some v := σ.lookup "v" | throw s!"{name} after no head"
      let some t := σ.lookup "t" | throw s!"{name} matched nothing"
      return ← orient (σs.lookup "t") s!"(Lawvere.Cert.R.«med-leg» {d} {tuple legs} {firstOf env.coneCerts} {k} {v} {t} {← prem 0})"
    | _ => pure ()
    -- two arrows into a limit with equal legs at the roots (the prover's: from them every vertex
    -- is reached along the edges), at two heads or a goal's two sides
    if rule == "lim-ext" || rule == "legs" then
      let some (n, es) := readShape shapeName | throw s!"the shape of {name}"
      let roots := (DShape.mk n es).cover false
      let eqs ← if rule == "lim-ext" then
          roots.zipIdx.mapM fun (_, k) => do pure s!"(Eq.trans (Eq.symm {← prem (2 * k)}) {← prem (2 * k + 1)})"
        else roots.zipIdx.mapM fun (_, k) => prem (3 + 2 * es.length + k)
      let agree := eqs.foldr (fun e acc => s!"(And.intro {e} {acc})") "True.intro"
      let (xv, yv) := if rule == "lim-ext" then ("x", "y") else ("l", "r")
      let some x := σ.lookup xv | throw s!"{name} of no {xv}"
      let some y := σ.lookup yv | throw s!"{name} of no {yv}"
      let skel := ", ".intercalate (es.map fun (i, j) => s!"({i}, {j})")
      let rootsT := ", ".intercalate (roots.map toString)
      return ← orient (σs.lookup xv) s!"(Lawvere.Cert.R.«lim-ext» {d} [{rootsT}] {n} rfl [{skel}] rfl (by decide) {x} {y} {agree})"
    match ruleIndex rule "leg-edge-" with
    | some (k, "") =>
      let (e, mem) ← edgeAt k
      let some v := σ.lookup "v" | throw s!"{name} after no head"
      let some x := σ.lookup "x" | throw s!"{name} matched nothing"
      return ← orient none s!"(Lawvere.Cert.R.«leg-edge» {d} {e} {mem} {v} {x} {← prem 0})"
    | _ => pure ()
    throw s!"the rule {name} of a diagram's shape has no lemma"
  -- a rule that holds by the definitions
  if unfolds name then
    -- a rewrite's term, or the variable a rule of the same kind matched
    let some m := matched <|> σs.lookup "w" <|> σs.lookup "t" | throw s!"the rule {name} matched nothing"
    return ← unfoldStep m true
  throw s!"the rule {name} has no lemma"
where
  /-- `<shape>-<rule>`, the shape being the digits, dots and dashes before a word. -/
  splitShapeRule (name : String) : Option (String × String) :=
    let cs := name.toList
    if !(cs.headD 'x').isDigit then none else
    -- the shape ends where a letter starts
    let rec go (pre : List Char) : List Char → Option (String × String)
      | '-' :: c :: rest => if c.isAlpha then some (String.ofList pre.reverse, String.ofList (c :: rest)) else go (c :: '-' :: pre) rest
      | c :: rest => go (c :: pre) rest
      | [] => none
    go [] cs
  ruleIndex (rule pre : String) : Option (Nat × String) :=
    if !rule.startsWith pre then none else
    let rest := (rule.drop pre.length).toString
    let digits := rest.takeWhile Char.isDigit
    match digits.toString.toNat? with
    | some k => some (k, (rest.drop digits.toString.length).toString)
    | none => none

end

/-- The Lean proof of an egglog proof: the shared steps as `have`s, then the proof. -/
def translate (env : TEnv) (hyps : Assumptions) : Except String (List String × String × Nat × List String × List String) := do
  let (root, st) ← (proof env hyps env.p.root).run {}
  pure (st.lines.toList, root, st.steps, st.rules.toList, st.hyps)

/-! ## Certificates -/

/-- What the certificates of a file have so far: the Lean text, the rules of the theorems
certified (and the laws), the proofs that admit mediating arrows, and a line per certificate. -/
structure Progress where
  lean : Array String := #[]
  theorems : List (String × String × List (String × Option String) × Ty) := []
  coconeCerts : List String := []
  coneCerts : List String := []
  /-- The declarations certified, by Lean name, with what each took. -/
  certs : Array (String × String) := #[]
  /-- The certificates written, by Lean name: only these can be accepted. -/
  emitted : Array String := #[]
  /-- The admitted statements each certificate written rests on, by their hypotheses' names. -/
  hyps : List (String × List String) := []
  /-- The source name of each admitted statement's hypothesis. -/
  hypRefs : List (String × String) := []
  /-- The hypotheses each definition read takes (`SEnv.defHyps`). -/
  defHyps : List ((Name × Name) × List String) := []
  /-- The laws each definition read takes (`SEnv.defLaws`). -/
  defLaws : List ((Name × Name) × List String) := []
  /-- The arrow symbols each definition read takes (`SEnv.defArs`). -/
  defArs : List ((Name × Name) × List Name) := []
  /-- The definitions read that take only the symbols their value reads. -/
  defPruned : List (Name × Name) := []
  notes : Array String := #[]
  /-- egglog's proof of each theory read so far. -/
  cache : Std.HashMap String (Option (EProof × Nat × Nat)) := {}

/-- Where the theories are, and how their proofs are found. -/
structure Setup where
  dir : System.FilePath
  egglog : String
  time : Nat
  memory : Nat
  /-- Read a proof already in the directory instead of running egglog again. -/
  reuse : Bool

abbrev CM := StateT Progress (ReaderT Setup IO)

/-- egglog's proof of the statement of a kept theory: its verdict replaced by `prove`. The time
it took, and the proof; none when there is no theory or egglog gives no proof. -/
def extract (tag : String) : CM (Option (EProof × Nat × Nat)) := do
  if let some r := (← get).cache.get? tag then return r
  let r ← extractOnce tag
  modify fun st => { st with cache := st.cache.insert tag r }
  return r
where
 extractOnce (tag : String) : CM (Option (EProof × Nat × Nat)) := do
  let st ← read
  let egg := st.dir / s!"{tag}.egg"
  let out := st.dir / s!"{tag}.proof"
  if st.reuse && (← out.pathExists) then
    let text ← IO.FS.readFile out
    match readEProof text with
    | .ok p => return some (p, 0, text.length)
    | .error e => throw (IO.userError s!"the derivation {tag}.proof is not read: {e}")
  unless ← egg.pathExists do return none
  let lines := (← IO.FS.readFile egg).splitOn "\n"
  let some cut := lines.findIdx? (· == "(run-schedule (run verdict))") | return none
  let input := st.dir / s!"{tag}.prove.egg"
  IO.FS.writeFile input ("\n".intercalate (lines.take cut ++ ["(prove (= $lhs $rhs))", ""]))
  let start ← IO.monoMsNow
  let run (f : System.FilePath) : IO IO.Process.Output := IO.Process.output {
    cmd := "bash"
    args := #["-c", s!"ulimit -v {st.memory}; exec timeout -k 2 {st.time} \"$0\" --proofs \"$1\"", st.egglog, f.toString] }
  let mut r ← run input
  -- egglog 3.0.0's proof extraction can panic at a subsumed rewrite (`ite-else`: "rule head
  -- doesn't produce claimed equality"): then again without subsumption, in a copy of the theory,
  -- which is not trusted either
  if r.exitCode == 101 then
    let plain := st.dir / s!"{tag}.prove-nosubsume.egg"
    IO.FS.writeFile plain (((← IO.FS.readFile input).replace " :subsume" ""))
    r ← run plain
  let ms := (← IO.monoMsNow) - start
  if r.exitCode == 124 || r.exitCode == 137 then
    throw (IO.userError s!"egglog --proofs on {tag} stopped at the limit of {st.time} s")
  -- egglog's prove fails when the statement is not in the e-graph: no derivation
  if r.exitCode != 0 then return none
  IO.FS.writeFile out r.stdout
  match readEProof r.stdout with
  | .ok p => return some (p, ms, r.stdout.length)
  | .error e => throw (IO.userError s!"egglog's derivation of {tag} is not read: {e}")

def liftE {α : Type} (x : Except String α) : CM α := match x with
  | .ok v => pure v
  | .error e => throw (IO.userError e)

/-- The egglog names of a sketch's symbols and a statement's object variables, as read here. -/
def constsOf (c : Checked) (sk : Sketch) (vars : List Name) : List (String × String) :=
  sk.obs.map (fun o => (obName (c.homeOf sk o false) o, ident "ob" o)) ++ sk.ars.map (fun (s, _) => (symName (c.homeOf sk s true) s, ident "ar" s))
    ++ vars.map fun x => ("V." ++ mangle x, ident "var" x)

def tenvOf (c : Checked) (st : Progress) (p : EProof) (consts : List (String × String)) : TEnv :=
  { p, consts, structural := c.structural,
    defs := c.sketches.flatMap fun s => s.defs.map fun d =>
      (defName s.name d.name, declName s.name d.name,
        ((st.defLaws.lookup (s.name, d.name)).getD ((s.laws.filter (·.seq < d.seq)).map fun l => ident "law" l.name))
          ++ ((st.defHyps.lookup (s.name, d.name)).getD []))
    uncurried := c.sketches.flatMap fun s => s.defs.filterMap fun d =>
      match d.tgt with
      | .exp .. => some (defName s.name d.name)
      | _ => none
    defMasks := c.sketches.flatMap fun s => s.defs.filterMap fun d =>
      (st.defArs.lookup (s.name, d.name)).map fun taken =>
        (defName s.name d.name, d.vars.length + s.obs.length, s.ars.map fun (x, _) => taken.contains x)
    runAts := c.sketches.flatMap fun s => s.defs.map fun d =>
      (runAtName s.name d.name, declName s.name d.name, d.vars.length + s.obs.length)
    datas := (allDatas c).map fun (k, d) => (k, d.name)
    dataDecls := (allDatas c).map (·.2)
    nestedComps := nestedComps c
    ctorCounts := (allDatas c).map fun (_, d) => (d.name, d.ctors.length)
    ctors := (allDatas c).flatMap fun (key, d) => d.ctors.map fun (k, _) => (s!"C.{(key.drop 2).toString}.{mangle k}", d.name, k)
    coconeCerts := st.coconeCerts, coneCerts := st.coneCerts }

/-- A data type's action on arrows, an arrow for each parameter (Emit's `mapCmds`): after a
constructor, the constructor at the targets, each leaf at a parameter moved by its arrow, a leaf
holding parameters in another data type moved by that one's action, the data type itself by the
action, any other leaf unchanged; the action in a context, the arrows' first argument the
context's point; and, proved, that it preserves identities and composites, at each value and as
an equation of arrows. None for a data type with no parameter. -/
def mapDecl (c : Checked) (d : PData) : Except String (List String) := do
  if d.params.isEmpty then return []
  let side (k : String) : SEnv := { c, sk := { name := "" }, vars := d.params.map fun x => (x, ident k x) }
  let isSelf : Ty → Bool
    | .app t _ => t == d.name
    | _ => false
  let names (k : String) := d.params.map (ident k)
  let binders (ks : List String) := String.join (ks.flatMap fun k => (names k).map fun x => s!" ({x} : Type)")
  let args (ks : List String) := String.join (ks.flatMap fun k => (names k).map (" " ++ ·))
  let self (k : String) := s!"({dataName d.name}{args [k]})"
  let mapName := ident "Map" d.name
  -- the arrow of each parameter, from its source to its target
  let arrowBinders (h a b : String) := String.join (d.params.map fun x => s!" ({ident h x} : {ident a x} → {ident b x})")
  -- the action at a leaf of the domain, the data type itself aside: none where it holds no parameter
  let mapArgs := args ["src", "tgt", "mh"]
  -- The action at a leaf of the domain: none where it holds no parameter; the data type itself
  -- the action (where it is nested, inside another data type, that one's action at this one); a
  -- record of parameters field by field, as the prover's action on a pair.
  let rec acting (a : Ty) (fuel : Nat) : Except String (Option String) := do
    match fuel with
    | 0 => throw "a field nested too deep"
    | fuel + 1 =>
    if isSelf a then return some s!"({mapName}{mapArgs})"
    if !a.hasVar then return none
    match a with
    | .var x => pure (some (ident "mh" x))
    | .app t targs =>
      let some _ := c.datas.find? (·.name == t) | throw s!"no data type {t}"
      let arrows ← targs.mapM fun b => do
        match ← acting b fuel with
        | some f => pure f
        | none => pure s!"(Idn {← sob (side "src") b})"
      let srcArgs ← targs.mapM (sob (side "src"))
      let tgtArgs ← targs.mapM (sob (side "tgt"))
      pure (some s!"({ident "Map" t}{String.join ((srcArgs ++ tgtArgs ++ arrows).map (" " ++ ·))})")
    | .row .record [(_, b)] => acting b fuel
    | .row .record ((_, b) :: rest@(_ :: _)) => do
      let f := (← acting b fuel).getD "(fun z => z)"
      let g := (← acting (.row .record rest) fuel).getD "(fun z => z)"
      pure (some s!"(fun z => ({f} z.1, {g} z.2))")
    | _ => throw s!"a parameter under {a.show}, which has no action"
  -- A leaf holding the data type inside another one: a helper, mutual with the action, moving
  -- each value inside by its constructors; that it is the other one's action, proved.
  let helperName (k : Name) (x : String) := identPath "MapN" [d.name, k, x]
  let helpers ← d.ctors.mapM fun (k, dom) => (domLeaves isSelf dom).filterMapM fun (x, a, _) => do
    if !nestedIn d.name a then return none
    let .app t targs := a | throw s!"the data type {d.name} nested in a field of {k} that is not a data type"
    let some dt := c.datas.find? (·.name == t) | throw s!"no data type {t}"
    if targs.any (nestedIn d.name) then throw s!"the data type {d.name} nested more than one level in {k}"
    let σt := dt.params.zip targs
    let tSelf : Ty → Bool
      | .app u _ => u == t
      | _ => false
    let cases ← dt.ctors.mapM fun (kt, domt) => do
      let ls := domLeaves tSelf domt
      let ys := ls.zipIdx.map fun (_, i) => s!"b{i}"
      let vals ← (ls.zip ys).mapM fun ((_, b, st), y) => do
        if st then return s!"({helperName k x}{mapArgs} {y})"
        match b with
        | .var p => match σt.lookup p with
          | some arg => match ← acting arg 8 with
            | some f => pure s!"({f} {y})"
            | none => pure y
          | none => throw s!"no parameter {p} of {t}"
        | _ => if nestedIn d.name (b.inst σt) || isSelf (b.inst σt) then throw s!"the data type {d.name} nested more than one level in {k}" else pure y
      pure s!"  | .{ident "k" kt}{String.join (ys.map (" " ++ ·))} => {dataName t}.{ident "k" kt}{String.join (vals.map (" " ++ ·))}"
    let src ← sob (side "src") a
    let tgt ← sob (side "tgt") a
    let some mapT ← acting a 8 | throw "no action"
    let defn := s!"def {helperName k x}{binders ["src", "tgt"]}{arrowBinders "mh" "src" "tgt"} : {src} → {tgt}\n" ++ "\n".intercalate cases
    let eq := s!"theorem {identPath "MapNeq" [d.name, k, x]}{binders ["src", "tgt"]}{arrowBinders "mh" "src" "tgt"} :\n    {helperName k x}{mapArgs} = {mapT} := by\n" ++
      s!"  funext t; induction t <;> simp_all [{helperName k x}, {ident "Map" t}, Idn, Pair, Comp, Fst, Snd]"
    let comp := if x != "v" then none else some <|
      s!"theorem {identPath "Mapk" [d.name, k]}{String.join (d.params.flatMap fun p => [s!" {"{"}{ident "src" p} : Type{"}"}", s!" {"{"}{ident "tgt" p} : Type{"}"}"])}{String.join (d.params.map fun p => s!" {"{"}{ident "mh" p} : {ident "src" p} → {ident "tgt" p}{"}"}")} {"{"}G : Type{"}"} {"{"}v : G → {src}{"}"} :\n" ++
      s!"    App ({mapName}{mapArgs}) (App ({ctorName d.name k}{args ["src"]}) v) = App ({ctorName d.name k}{args ["tgt"]}) (App {mapT} v) :=\n" ++
      s!"  funext fun z => congrArg {dataName d.name}.{ident "k" k} (congrFun ({identPath "MapNeq" [d.name, k, x]}{mapArgs}) (v z))"
    pure (some (x, defn, eq, comp))
  let helpers := (d.ctors.zip helpers).flatMap fun ((k, _), hs) => hs.map fun h => (k, h)
  let cases ← d.ctors.mapM fun (k, dom) => do
    let ls := domLeaves isSelf dom
    let xs := ls.zipIdx.map fun (_, i) => s!"a{i}"
    let moved ← (ls.zip xs).mapM fun ((x, a, s), y) => do
      if s then pure s!"({mapName}{mapArgs} {y})"
      else if nestedIn d.name a then pure s!"({helperName k x}{mapArgs} {y})"
      else match ← acting a 8 with
        | some f => pure s!"({f} {y})"
        | none => pure y
    pure s!"  | .{ident "k" k}{String.join (xs.map (" " ++ ·))} => {dataName d.name}.{ident "k" k}{String.join (moved.map (" " ++ ·))}"
  let map := s!"def {mapName}{binders ["src", "tgt"]}{arrowBinders "mh" "src" "tgt"} : {self "src"} → {self "tgt"}\n" ++ "\n".intercalate cases
  let map := if helpers.isEmpty then map else "mutual\n" ++ "\n".intercalate (map :: helpers.map (·.2.2.1)) ++ "\nend"
  let nestedLemmas := helpers.flatMap fun (_, _, _, eq, comp) => eq :: comp.toList
  let mapIn := s!"def {ident "MapIn" d.name}{binders ["src", "tgt"]} (E : Type){String.join (d.params.map fun x => s!" ({ident "mh" x} : E × {ident "src" x} → {ident "tgt" x})")} :\n" ++
    s!"    E × {self "src"} → {self "tgt"} :=\n  fun p => {mapName}{args ["src", "tgt"]}{String.join (d.params.map fun x => s!" (fun y => {ident "mh" x} (p.1, y))")} p.2"
  -- the lemmas, by induction on the value (Lean's, the data type not being nested here) and the
  -- lemmas of the actions it uses
  let others := (d.ctors.flatMap fun (_, dom) => (domLeaves isSelf dom).flatMap fun (_, a, s) =>
      if s then [] else (a.sites (· == .ob)).filterMap fun st => match st.ty? with
        | some (.app t _) => if t != d.name then some t else none
        | _ => none).eraseDups
  let simps (k : String) := ", ".intercalate ([mapName, "Idn", "Comp"] ++ others.map (ident k ·))
  let idAt := s!"theorem {ident "Mapidat" d.name}{binders ["src"]} :\n    ∀ t : {self "src"}, {mapName}{args ["src", "src"]}{String.join (d.params.map fun x => s!" (Idn {ident "src" x})")} t = t := by\n" ++
    s!"  intro t; induction t <;> simp_all [{simps "Mapidat"}]"
  let id := s!"theorem {ident "Mapid" d.name}{binders ["src"]} :\n    {mapName}{args ["src", "src"]}{String.join (d.params.map fun x => s!" (Idn {ident "src" x})")} = Idn {self "src"} :=\n" ++
    s!"  funext ({ident "Mapidat" d.name}{args ["src"]})"
  let comp3 := String.join (d.params.map fun x => s!" (Comp {ident "mh" x} {ident "mk" x})")
  let compAt := s!"theorem {ident "Mapcompat" d.name}{binders ["src", "mid", "tgt"]}{arrowBinders "mh" "src" "mid"}{arrowBinders "mk" "mid" "tgt"} :\n" ++
    s!"    ∀ t : {self "src"}, {mapName}{args ["mid", "tgt", "mk"]} ({mapName}{args ["src", "mid", "mh"]} t) = {mapName}{args ["src", "tgt"]}{comp3} t := by\n" ++
    s!"  intro t; induction t <;> simp_all [{simps "Mapcompat"}]"
  let comp := s!"theorem {ident "Mapcomp" d.name}{binders ["src", "mid", "tgt"]}{arrowBinders "mh" "src" "mid"}{arrowBinders "mk" "mid" "tgt"} :\n" ++
    s!"    Comp ({mapName}{args ["src", "mid", "mh"]}) ({mapName}{args ["mid", "tgt", "mk"]}) = {mapName}{args ["src", "tgt"]}{comp3} :=\n" ++
    s!"  funext ({ident "Mapcompat" d.name}{args ["src", "mid", "tgt", "mh", "mk"]})"
  -- (for a nested data type the lemmas would need its own recursion: not given)
  if !helpers.isEmpty then return [map, mapIn] ++ nestedLemmas
  pure [map, mapIn, idAt, id, compAt, comp]

/-- A source with a hole at the component `path`, a data type: the Lean type with `G` there, as a
function of `G`; the arrow into the source from it that is the identity elsewhere and `f` at the
hole; the split of a point of the source into the point with the unit at the hole and the component
there, by `rfl`; and the source with the hole at the stage `G`. None of these is trusted: the
induction principle's conclusion is the statement, and Lean checks the split. -/
partial def holeAt (env : SEnv) (src : Ty) (path : List Name) (hole : String) :
    Except String (String × String × String × String) := do
  let r ← ty src path "G"
  let rm ← rebuild src path "x" fun e => s!"(f {e})"
  let q ← rebuild src path "p" fun _ => "()"
  let t ← get src path "p"
  pure (s!"(fun (G : Type) => {r})", s!"(fun (G : Type) (f : G → {hole}) (x : {r}) => {rm})",
    s!"(fun p => ⟨{q}, {t}, rfl⟩)", r)
where
  /-- `x`'s components in a record of n fields: `x` itself for one, else `x.1`, `x.2.1`, … -/
  go (x : String) : Nat → List String
    | 0 => [x]
    | n + 1 => s!"{x}.1" :: go s!"{x}.2" n
  fields (x : String) (n : Nat) : List String := if n == 0 then [] else go x (n - 1)
  prodText : List String → String
    | [] => "Unit"
    | [a] => a
    | a :: rest => s!"({a} × {prodText rest})"
  ty (a : Ty) (path : List Name) (g : String) : Except String String :=
    match path, a with
    | [], _ => pure g
    | l :: rest, .row .record row => do
      let parts ← row.mapM fun (k, b) => if k == l then ty b rest g else sob env b
      pure (prodText parts)
    | _, _ => throw "a path into an object that is not a record"
  rebuild (a : Ty) (path : List Name) (x : String) (f : String → String) : Except String String :=
    match path, a with
    | [], _ => pure (f x)
    | l :: rest, .row .record row => do
      let parts ← (row.zip (fields x row.length)).mapM fun ((k, b), xi) =>
        if k == l then rebuild b rest xi f else pure xi
      pure (tuple parts)
    | _, _ => throw "a path into an object that is not a record"
  get (a : Ty) (path : List Name) (x : String) : Except String String :=
    match path, a with
    | [], _ => pure x
    | l :: rest, .row .record row => do
      let some (b, xi) := (row.zip (fields x row.length)).find? (·.1.1 == l) |>.map fun ((_, b), xi) => (b, xi)
        | throw s!"no field {l}"
      get b rest xi
    | _, _ => throw "a path into an object that is not a record"

/-- The binder of an admitted statement's hypothesis: the statement is the definition of the same
name of kind `admstmt`. -/
def hypBinder (h : String) : String := s!"({h} : l_admstmt_{(h.drop 6).toString})"

/-- A side of a statement at the ends the checker gives the statement. -/
def ascribed (env : SEnv) (src tgt : Ty) (side : String) : Except String String := do
  pure s!"({side} : {← sob env src} → {← sob env tgt})"

/-- The certificate of `lhs = rhs`, the equation `name` of the sketch, from the theories `tag`:
directly, else by induction on the component of its source (of its uncurried source, into an
exponential) that the prover's induction succeeded on, a scope per constructor. -/
def certifyEquation (c : Checked) (sk : Sketch) (env : SEnv) (binders : List String) (vars : List Name)
    (name : String) (src tgt : Ty) (lhs rhs : Tm Ty) (tag : String) (extra : List String := []) : CM Bool := do
  -- the statement's sides, at the ends the checker gives it: a reading of either side as an
  -- arrow of other ends is a type error
  let L ← liftE (ascribed env src tgt (← liftE (sarr env none lhs)))
  let R ← liftE (sarr env none rhs)
  -- the certificate's text, the admitted statements it uses its hypotheses
  let emit (body : List String) (hs : List String) : CM Unit := do
    -- the statement's own cones may rest on admissions too
    let hs := (extra ++ hs).eraseDups
    let text := s!"theorem {name}{String.join ((binders ++ hs.map hypBinder).map (" " ++ ·))} :\n    {L} = {R} := by\n" ++ "\n".intercalate body
    modify fun st => { st with lean := st.lean.push text, emitted := st.emitted.push name, hyps := st.hyps ++ [(name, hs)] }
  let consts := constsOf c sk vars
  let body (p : EProof) (scope : List (String × String)) (hyps : Assumptions) (direct : Bool) :
      CM (List String × Nat × Nat × Nat × List String) := do
    let st ← get
    let start ← IO.monoMsNow
    let (haves, root, steps, rules, rests) ← liftE (translate (tenvOf c st p (scope ++ consts)) hyps)
    let ms := (← IO.monoMsNow) - start
    -- into an exponential the prover compares the two sides uncurried (curried, in a file with
    -- free models: there the prelude uncurries them)
    let root := match tgt with
      | .exp .. => if direct && !c.structural then s!"(Lawvere.Cert.R.uncurried {root})" else root
      | _ => root
    pure (haves ++ [s!"  exact {root}"], steps, rules.length, ms, rests)
  let known := (← get).theorems
  let counts := (allDatas c).map fun (k, d) => (k, d.ctors.length)
  let asBase : Assumptions := { theorems := known, ctorCounts := counts }
  let report (what : String) := modify fun st => { st with certs := st.certs.push (name, what) }
  -- The prover tries induction only when the direct search fails, and stops at the first
  -- component whose every scope it proves: the induction to read is the last one it wrote.
  let srcTy := match tgt with
    | .exp p _ => if c.structural then src else Ty.pair src p
    | _ => src
  let comps := (Ty.leaves srcTy).filter fun (_, a) => match a with
    | .app t _ => (c.datas.find? (·.name == t)).isSome
    | .sym o => (sk.dataOf o).isSome
    | _ => false
  let files := (← (← read).dir.readDir).map (·.fileName)
  let tried := comps.zipIdx.filter fun (_, i) => files.any (·.startsWith s!"{tag}.ind{i + 1}.")
  let some ((path, a), i) := tried.getLast?
    | -- directly
      let some (p, ems, bytes) ← extract tag
        | report "no derivation: egglog gives none (the prover did not prove it)"; return false
      try
        let (lines, steps, rules, tms, rests) ← body p [] asBase true
        emit lines rests
        report s!"direct (translated); {steps} steps, {rules} rules; egglog --proofs {ems} ms, {bytes} bytes; translation {tms} ms"
        return true
      catch e =>
        report s!"not translated: {e}"
        return false
  let at_ := showPath path
  let some (d, pars) := (match a with
      | .app dn pars => (c.datas.find? (fun (x : PData) => x.name == dn)).map (·, pars)
      | .sym o => (env.sdatas.lookup o).map fun pd => (pd, pd.params.map Ty.sym)
      | _ => none)
    | report s!"not certified yet: proved by induction on {at_}, of no data type read"; return false
  let indTag := s!"{tag}.ind{i + 1}"
  -- a statement the prover did not prove has no scope with a derivation: nothing to check
  let found ← d.ctors.filterM fun (k, _) => do pure ((← extract s!"{indTag}.{mangle k}").isSome)
  if found.isEmpty then
    report "no derivation: egglog gives none (the prover did not prove it)"; return false
  let parsL ← liftE (pars.mapM (sob env))
  let (rT, rm, split, stage) ← liftE (holeAt env srcTy path (← liftE (sob env a)))
  let isSelf : Ty → Bool
    | .app t _ => t == d.name
    | _ => false
  let inst := d.params.zip pars
  let mut bullets : List String := []
  let mut said : List String := []
  let mut rested : List String := []
  for (k, dom) in d.ctors do
    let leaves := domLeaves isSelf dom
    let ihs := (leaves.filter (·.2.2)).map fun (x, _, _) => (x, ident "ih" x)
    -- the prover's symbol of each leaf, and of each component of a leaf whose object is a product
    let symbols := leaves.flatMap fun (x, b, s) =>
      if s then [(x, ident "leaf" x)]
      else (prodParts (b.inst inst) x "").map fun (y, pr) =>
        (y, if pr.isEmpty then ident "leaf" x else s!"(fun g => ({ident "leaf" x} g){pr})")
    let scope := (if leaves.isEmpty then [] else [(s!"G.s.{mangle k}", "G")]) ++
      symbols.map fun (y, t) => (s!"F.s.{mangle k}.{y}", t)
    let intro := if leaves.isEmpty then [] else
      [s!"intro G{String.join (leaves.map fun (x, _, _) => " " ++ ident "leaf" x)}{String.join (ihs.map fun (_, h) => " " ++ h)}"]
    match ← extract s!"{indTag}.{mangle k}" with
    | none => said := said ++ [s!"{k}: no derivation"]
    | some (p, ems, bytes) =>
      let hyps := { asBase with ihs := ihs, stage := if leaves.isEmpty then none else some stage }
      try
        let (lines, steps, rules, tms, rests) ← body p scope hyps false
        rested := (rested ++ rests).eraseDups
        -- each case by the name of its constructor's hole: a scope missing leaves its goal unsolved
        bullets := bullets ++ [s!"  case {ident "case" k} =>\n    " ++ "\n    ".intercalate (intro ++ lines.map (·.drop 2 |>.toString))]
        said := said ++ [s!"{k}: {steps} steps, {rules} rules, egglog --proofs {ems} ms, {bytes} bytes, translation {tms} ms"]
      catch e => said := said ++ [s!"{k}: not translated: {e}"]
  let holes := String.join (d.ctors.map fun (k, _) => s!" ?{ident "case" k}")
  let ind := s!"{indName d.name}{String.join (parsL.map (" " ++ ·))} {rT} {rm} {split} _ _{holes}"
  let refine := match tgt with
    | .exp .. => if c.structural then s!"  refine {ind}" else s!"  refine Lawvere.Cert.R.uncurried ({ind})"
    | _ => s!"  refine {ind}"
  emit (refine :: bullets) rested
  let whole := if bullets.length == d.ctors.length then "every scope translated" else "NOT every scope translated"
  report s!"by induction on {at_} ({whole}): {"; ".intercalate said}"
  return true

/-- The proof that a mediating arrow's cone or cocone commutes: each edge by the definitions, or
by the certificate of what it owes. -/
def admission (env : SEnv) (cone : Tm Ty) (owed : List String) : Except String (String × String × Bool) := do
  let .mediate k _ _ mcx legs a b := cone | throw "not a mediating arrow"
  let inCx := if mcx.isUnit then none else some mcx
  let fs ← legs.mapM fun (_, f) => sarr env inCx f
  let (vs, es, isCo) ← match k, a, b with
    | .variant, .dia .variant _ vs es, _ => pure (vs, es, true)
    | .record, _, .dia .record _ vs es => pure (vs, es, false)
    | _, _, _ => throw "a mediating arrow of a discrete diagram"
  let dia ← sdia env vs es
  let edges (tac : String) := es.foldr (fun _ acc => s!"(And.intro (by first | rfl{tac}) {acc})") "True.intro"
  if isCo && inCx.isSome then
    -- at each point of the context, each edge from what is owed at the pair of it and the source
    let tac := String.join (owed.map fun o => s!" | exact funext fun l_x => congrFun {o} (l_c, l_x)")
    return (s!"CoconeCP {dia} {tuple fs}", s!"(fun l_c => {edges tac})", true)
  let tac := String.join (owed.map fun o => s!" | exact {o}")
  pure (s!"{if isCo then "CoconeP" else "ConeP"} {dia} {tuple fs}", edges tac, isCo)

/-- The theories of a statement: those the prover posed with every admitted statement (tag
`.admitted`), which it writes only when the others do not prove it, else its own. -/
def theoryTag (tag : String) : CM String := do
  let files := (← (← read).dir.readDir).map (·.fileName)
  let adm := s!"{tag}.admitted"
  pure (if files.any fun f => f == s!"{adm}.egg" || f.startsWith s!"{adm}." then adm else tag)

/-- The arrow symbols of its sketch a definition's value reads: in its body and ends, in the
definitions it uses, in the images of the models it is at, by the sketch their names are read in.
A definition with no cone takes only these (one declared after it may have its type in terms of
it). -/
def usedArs (c : Checked) (sk : Sketch) (d : Def) : List Name :=
  let homes := sketchFamily c sk
  let seen := (Site.universe c (fun _ => true) [⟨sk.name, .defn d⟩]).filterMap fun st =>
    match st.part with
    | .tm (.sym s _ _) => if homes.contains st.sk then some s else none
    | _ => none
  (sk.ars.map (·.1)).filter seen.contains

/-- What the definitions read so far take, as an environment's. -/
def knownDefs : CM SEnv := do
  let st ← get
  pure { c := {}, sk := { name := "" }, defHyps := st.defHyps, defLaws := st.defLaws, defArs := st.defArs }

/-- The hypotheses the reading of these expressions takes: those of the definitions they use. -/
def hypsOf (st : Progress) (sk : Sketch) (ts : List (Tm Ty)) : List String :=
  ((Site.defRefs (ts.map fun t => ⟨sk.name, .tm t⟩)).flatMap fun r => (st.defHyps.lookup r).getD []).eraseDups

/-- What a declaration's mediating arrows owe, each equation certified (`kinds` names the
certificates and admissions: a definition's and a theorem's are apart), and the proof that each
cone commutes from them, a cone inside another admitted first, its legs read with that proof: the
proofs the declaration's mediating arrows are read with. -/
def certifyCones (c : Checked) (sk : Sketch) (envV : SEnv) (binders : List String) (vars : List Name)
    (ref : String) (who : Name) (kinds : String × String) (owed : List Owed) (cones : List (Tm Ty)) (args : String)
    (proved : Bool) (tagBase unproved : String) (ars : List Name := sk.ars.map (·.1)) : CM (List String × List String) := do
  let mut owedNames : List String := []
  -- the admitted statements what is owed rests on: the admissions rest on them too
  let mut rests : List String := []
  let mut coneNames : List String := []
  let mut admitted : List Nat := []
  let mut why : List (Nat × String) := []
  -- each mediating arrow admitted by a proof of its cone once neither it nor a cone inside it is
  -- owed, as the prover poses them: before each equation, the cones ready then, and at the end
  -- the rest; an equation is read with the cones admitted before it
  for i in [0:owed.length + 1] do
    let pending := (owed.drop i).map (·.cone)
    for (cone, j) in cones.zipIdx do
      if admitted.contains j || cone.cones.any fun k => pending.any (·.beq k) then continue
      match admission { envV with owed := coneNames } cone owedNames with
      | .ok (ty, pf, isCo) =>
        let name := identNth kinds.2 sk.name who (j + 1)
        modify fun st => { st with lean := st.lean.push s!"theorem {name}{String.join ((binders ++ rests.map hypBinder).map (" " ++ ·))} :\n    {ty} :=\n  {pf}" }
        let hs := String.join (rests.map (" " ++ ·))
        -- a law's proof is not found by unification: the certificate's binder of that name, which
        -- only a statement over the same sketch has; a symbol not in the cone's type is not found
        -- by unification either: then the binders of the same names, which a statement over the
        -- sketch has
        let holes := s!"({name}{String.join ((vars ++ sk.obs ++ ars).map fun _ => " _")}{String.join (envV.laws.map (" " ++ ·))}{hs})"
        let own := s!"({name}{String.join (vars.map fun _ => " _")}{String.join (sk.obs.map (" " ++ ident "ob" ·))}{String.join (ars.map (" " ++ ident "ar" ·))}{String.join (envV.laws.map (" " ++ ·))}{hs})"
        let use := firstOf [holes, own]
        coneNames := coneNames ++ [s!"({name}{args}{hs})"]
        admitted := admitted ++ [j]
        modify fun st => if isCo then { st with coconeCerts := st.coconeCerts ++ [use] } else { st with coneCerts := st.coneCerts ++ [use] }
      | .error e => why := why ++ [(j, e)]
    let some o := owed[i]? | continue
    let name := identNth kinds.1 sk.name who (i + 1)
    let tagO := s!"{tagBase}.owed{i + 1}"
    let _ ← try
        -- only what the prover proved has a derivation: the others are not extracted
        if proved then certifyEquation c sk { envV with owed := coneNames } binders vars name o.law.src o.law.tgt o.law.lhs o.law.rhs tagO
        else do modify fun st => { st with certs := st.certs.push (name, unproved) }; pure false
      catch e => do
        modify fun st => { st with certs := st.certs.push (name, s!"not read: {e}") }
        pure false
    let hs := ((← get).hyps.lookup name).getD []
    rests := (rests ++ hs).eraseDups
    owedNames := owedNames ++ [s!"({name}{args}{String.join (hs.map (" " ++ ·))})"]
  for (_, j) in cones.zipIdx do
    if !admitted.contains j then
      modify fun st => { st with notes := st.notes.push s!"{ref}: its cone is not read: {((why.reverse).lookup j).getD ""}" }
  pure (coneNames, rests)

/-- The Lean declarations of a checked file, and the certificate of each theorem and each
definition's debt for which egglog gives a derivation. -/
def certifyAll (c : Checked) (proved : String → String → Bool) : CM Unit := do
  let unproved := "no derivation: egglog gives none (the prover did not prove it)"
  for (sk, p) in c.placed do
    match p with
    | .pdata d =>
      match dataDecl c d with
      | .ok ls =>
        modify fun st => { st with lean := st.lean ++ ls.toArray }
        match mapDecl c d with
        | .ok ms => modify fun st => { st with lean := st.lean ++ ms.toArray }
        | .error e => modify fun st => { st with notes := st.notes.push s!"the action of {d.name}: not read: {e}" }
      | .error e => modify fun st => { st with notes := st.notes.push s!"the data type {d.name}: not read: {e}" }
    | .fdata d => modify fun st => { st with notes := st.notes.push s!"the data type {d.name}, free on {d.free}: not read yet" }
    | .model m =>
      -- A model between sketches owes its source's laws over the generic model of its target (the
      -- sketch it is placed in): each certified like a theorem of that sketch, under its laws.
      let owed := c.obligations.filter (·.model == some m.name)
      let some (env, binders) := (sketchEnv c sk m.seq (← knownDefs)).toOption
        | modify fun st => { st with certs := st.certs ++ (owed.zipIdx.map fun (_, i) =>
            (identNth "mowed" sk.name m.name (i + 1), "not read: its sketch is not read")).toArray }
      let st0 ← get
      let envV := { env with defHyps := st0.defHyps, defLaws := st0.defLaws, defArs := st0.defArs }
      let tagBase ← theoryTag (mangle m.name)
      for (o, i) in owed.zipIdx do
        let name := identNth "mowed" sk.name m.name (i + 1)
        if !proved "debt" m.name then
          modify fun st => { st with certs := st.certs.push (name, unproved) }
          continue
        let _ ← try certifyEquation c sk envV binders [] name o.src o.tgt o.lhs o.rhs s!"{tagBase}.owed{i + 1}"
          catch e => do
            modify fun st => { st with certs := st.certs.push (name, s!"not read: {e}") }
            pure false
    | .data d =>
      match do let (_, pd) ← freeData sk d; pure ((← dataDecl c pd) ++ ((mapDecl c pd).toOption.getD [])) with
      | .ok ls => modify fun st => { st with lean := st.lean ++ ls.toArray }
      | .error e => modify fun st => { st with notes := st.notes.push s!"the data type {d.name} of {sk.name}: not read: {e}" }
    | .law l =>
      -- a law is a hypothesis of what is stated over its sketch: its rule rests on it there
      let rule := if sk.name.isEmpty then mangle l.name else s!"{mangle sk.name}.{mangle l.name}"
      modify fun st => { st with theorems := st.theorems ++ [(rule, ident "law" l.name, [], l.tgt)] }
    | .defn d =>
      let ref := showRef (sk.name, d.name)
      let tagBase ← theoryTag (mangle ref)
      let some (env, binders) := (sketchEnv c sk d.seq (← knownDefs)).toOption
        | modify fun st => { st with
            notes := st.notes.push s!"{ref}: its sketch is not read",
            certs := st.certs ++ (d.body.owed.zipIdx.map fun (_, i) =>
              (identNth "owed" sk.name d.name (i + 1), "not read: its sketch is not read")).toArray }
      let st0 ← get
      let envV := { env with vars := env.vars ++ d.vars.map (fun x => (x, ident "var" x)), defHyps := st0.defHyps }
      let envV := { envV with defLaws := st0.defLaws, defArs := st0.defArs }
      -- The arrow symbols it takes: those its value reads, when it has no cone and uses only
      -- definitions that take only those (a cone's proof may use any symbol); else all.
      -- (a definition of another sketch is used at a model there: at its images, which are this
      -- one's expressions)
      let family := sketchFamily c sk
      let prunable := d.body.cones.isEmpty && (Site.defRefs [⟨sk.name, .tm d.body⟩]).all fun r =>
        st0.defPruned.contains r || !family.contains r.1
      let boundArs := env.ars.map (·.1)
      let taken := if prunable then (usedArs c sk d).filter boundArs.contains else boundArs
      let dropped := (sk.ars.map (·.1)).filter (!taken.contains ·)
      let binders := d.vars.map (fun x => s!"({ident "var" x} : Type)") ++
        binders.filter fun b => !dropped.any fun x => b.startsWith s!"({ident "ar" x} :"
      -- the laws it takes: those before it, if a cone's proof or a definition it uses may rest on them
      let refs := Site.defRefs [⟨sk.name, .tm d.body⟩]
      let takesLaws := !d.body.cones.isEmpty || refs.any fun r => !((st0.defLaws.lookup r).getD []).isEmpty
      let defBinders := if takesLaws then binders else binders.take (binders.length - env.laws.length)
      let args := String.join (d.vars.map (" " ++ ident "var" ·)) ++ String.join (sk.obs.map (" " ++ ident "ob" ·))
        ++ String.join (taken.map (" " ++ ident "ar" ·))
        ++ String.join (env.laws.map (" " ++ ·))
      -- the hypotheses of the definitions it uses
      let used := hypsOf st0 sk [d.body]
      let usedArgs := String.join (used.map (" " ++ ·))
      let (coneNames, rests) ← if d.admitted then do
          -- An admitted definition: the proof of each of its cones is a hypothesis, which it takes,
          -- and so does every statement whose reading uses it; their lines name the definition.
          let mut names : List String := []
          for (cone, j) in d.body.cones.zipIdx do
            match admission { envV with owed := names } cone [] with
            | .ok (ty, _, isCo) =>
              let hyp := identNth "hyp" sk.name d.name (j + 1)
              let bs := binders ++ used.map hypBinder
              let stmt := if bs.isEmpty then ty else s!"∀ {" ".intercalate bs}, {ty}"
              let holes := s!"({hyp}{String.join ((d.vars ++ sk.obs ++ taken).map fun _ => " _")}{String.join (env.laws.map (" " ++ ·))}{usedArgs})"
              modify fun st => { st with
                lean := st.lean.push s!"abbrev {identNth "admstmt" sk.name d.name (j + 1)} : Prop :=\n  {stmt}",
                hypRefs := st.hypRefs ++ [(hyp, ref)],
                coconeCerts := if isCo then st.coconeCerts ++ [holes] else st.coconeCerts,
                coneCerts := if isCo then st.coneCerts else st.coneCerts ++ [holes] }
              names := names ++ [s!"({hyp}{args}{usedArgs})"]
            | .error e => modify fun st => { st with notes := st.notes.push s!"{ref}: its cone is not read: {e}" }
          pure (names, (d.body.cones.zipIdx.map fun (_, j) => identNth "hyp" sk.name d.name (j + 1)))
        else certifyCones c sk envV binders d.vars ref d.name ("owed", "adm") d.body.owed d.body.cones args (proved "debt" ref) tagBase unproved taken
      let hyps := (used ++ rests).eraseDups
      match sarr { envV with owed := coneNames } (if d.ctx.isUnit then none else some d.ctx) d.body,
            sob envV d.src, sob envV d.tgt with
      | .ok body, .ok a, .ok b =>
        let src := if d.ctx.isUnit then a else s!"{(sob envV d.ctx).toOption.getD "_"} × {a}"
        modify fun st => { st with
          lean := st.lean.push s!"def {declName sk.name d.name}{String.join ((defBinders ++ hyps.map hypBinder).map (" " ++ ·))} :\n    {src} → {b} :=\n  {body}",
          defHyps := st.defHyps ++ [((sk.name, d.name), hyps)],
          defLaws := st.defLaws ++ [((sk.name, d.name), if takesLaws then env.laws else [])],
          defArs := st.defArs ++ [((sk.name, d.name), taken)],
          defPruned := if prunable then st.defPruned ++ [(sk.name, d.name)] else st.defPruned }
      | .error e, _, _ | _, .error e, _ | _, _, .error e =>
        modify fun st => { st with notes := st.notes.push s!"{ref}: not read: {e}" }
    | .theorem t =>
      let ref := showRef (sk.name, t.law.name)
      let tname := thmName sk.name t.law.name
      let some (env, binders) := (sketchEnv c sk t.seq (← knownDefs)).toOption
        | modify fun st => { st with certs := st.certs.push (tname, "not read: its sketch is not read") }
      let st0 ← get
      let envV := { env with vars := env.vars ++ t.law.vars.map (fun x => (x, ident "var" x)), defHyps := st0.defHyps }
      let envV := { envV with defLaws := st0.defLaws, defArs := st0.defArs }
      let binders := t.law.vars.map (fun x => s!"({ident "var" x} : Type)") ++ binders
      -- the symbols it is stated over: the sketch's, but those whose types use a definition not yet
      -- read (declared after it)
      let bound := env.ars.map (·.1)
      let args := String.join (t.law.vars.map (" " ++ ident "var" ·)) ++ String.join (sk.obs.map (" " ++ ident "ob" ·))
        ++ String.join (bound.map (" " ++ ident "ar" ·)) ++ String.join (env.laws.map (" " ++ ·))
      let name := thmName sk.name t.law.name
      -- its rule, for what follows: the arguments a step's substitution gives
      let rule := if sk.name.isEmpty then mangle t.law.name else s!"{mangle sk.name}.{mangle t.law.name}"
      let params := t.law.vars.map (fun x => ("x-" ++ mangle x, none))
        ++ sk.obs.map (fun o => ("o-" ++ mangle o, if sk.isFree then none else some (ident "ob" o)))
        ++ bound.map (fun s => ("s-" ++ mangle s, if sk.isFree then none else some (ident "ar" s)))
        ++ env.laws.map fun l => ("", some l)
      if t.admitted then
        -- An admitted statement has no proof: what is proved with it is certified under it, its
        -- statement the hypothesis `l_hyp_…` of each certificate that uses it, which its line names.
        let hyp := identIn "hyp" sk.name t.law.name
        match (do pure (← ascribed envV t.law.src t.law.tgt (← sarr envV none (t.steps.headD default)), ← sarr envV none (t.steps.getLastD default))) with
        | .ok (L, R) =>
          let hs := hypsOf (← get) sk t.steps
          let bs := binders ++ hs.map hypBinder
          let stmt := if bs.isEmpty then s!"{L} = {R}" else s!"∀ {" ".intercalate bs}, {L} = {R}"
          modify fun st => { st with
            lean := st.lean.push s!"abbrev {identIn "admstmt" sk.name t.law.name} : Prop :=\n  {stmt}",
            theorems := st.theorems ++ [(rule, hyp, params ++ hs.map fun h => ("", some h), t.law.tgt)],
            hypRefs := st.hypRefs ++ [(hyp, ref)],
            certs := st.certs.push (tname, "admitted: not proved, no certificate; its statement is a hypothesis of what is proved with it") }
        | .error e =>
          modify fun st => { st with certs := st.certs.push (tname, s!"admitted: not proved, no certificate; its statement is not read: {e}") }
        continue
      if !proved "theorem" ref then
        modify fun st => { st with certs := st.certs.push (tname, unproved) }
        continue
      -- the cones in its statement: what they owe, certified, admits them
      let (coneNames, coneRests) ← certifyCones c sk envV binders t.law.vars ref t.law.name ("owedT", "admT") (t.steps.flatMap Tm.owed)
        (t.steps.flatMap Tm.cones) args true (← theoryTag (mangle ref)) unproved bound
      let envV := { envV with owed := coneNames }
      -- the hypotheses its statement's reading takes: of its cones, of the definitions it uses
      let coneRests := (hypsOf (← get) sk t.steps ++ coneRests).eraseDups
      let pairs := t.steps.zip (t.steps.drop 1)
      let done ← try
          let tagBase ← theoryTag (mangle ref)
          if let [(l, r)] := pairs then certifyEquation c sk envV binders t.law.vars name t.law.src t.law.tgt l r tagBase coneRests
          else
            -- a chain: each step, then the equation of its ends by transitivity
            let mut all := true
            let mut names : List String := []
            for ((l, r), i) in pairs.zipIdx do
              let stepName := identNth "step" sk.name t.law.name (i + 1)
              let ok ← certifyEquation c sk envV binders t.law.vars stepName t.law.src t.law.tgt l r s!"{tagBase}.step{i + 1}" coneRests
              all := all && ok
              let hs := ((← get).hyps.lookup stepName).getD []
              names := names ++ [s!"({stepName}{args}{String.join (hs.map (" " ++ ·))})"]
            let some first := t.steps.head? | pure false
            let some last := t.steps.getLast? | pure false
            let L ← liftE (ascribed envV t.law.src t.law.tgt (← liftE (sarr envV none first)))
            let R ← liftE (sarr envV none last)
            let pf := match names.reverse with
              | [] => "rfl"
              | lastStep :: before => before.foldl (fun acc s => s!"(Eq.trans {s} {acc})") lastStep
            let hs := (← get).hyps.filter (fun (n, _) => pairs.zipIdx.any fun (_, i) => n == identNth "step" sk.name t.law.name (i + 1))
              |>.flatMap (·.2) |>.eraseDups
            modify fun st => { st with
              lean := st.lean.push s!"theorem {name}{String.join ((binders ++ hs.map hypBinder).map (" " ++ ·))} :\n    {L} = {R} :=\n  {pf}",
              emitted := st.emitted.push name, hyps := st.hyps ++ [(name, hs)],
              certs := st.certs.push (name, s!"a chain of {pairs.length} steps") }
            pure all
        catch e => do
          modify fun st => { st with certs := st.certs.push (name, s!"not read: {e}") }
          pure false
      match done with
      | true =>
        -- its rule passes on the hypotheses it rests on
        let hs := ((← get).hyps.lookup name).getD []
        modify fun st => { st with theorems := st.theorems ++ [(rule, name, params ++ hs.map fun h => ("", some h), t.law.tgt)] }
      | false => pure ()
  -- the laws of each sketch, as the rules of its theory: a hypothesis of what is stated over it
  pure ()

/-! ## The Lean check -/

def header : String := "import LawvereNext.Cert.Rules
import LawvereNext.Cert.Stages

set_option autoImplicit false
set_option linter.unusedVariables false
set_option maxRecDepth 20000
set_option maxHeartbeats 4000000
set_option maxErrors 100000

open Lawvere.Cert
"

/-- What came of each statement. -/
inductive Outcome where
  | accepted
  /-- egglog gives no derivation: the prover did not prove it. -/
  | absent
  | admitted
  | failed
deriving BEq

/-- The certificates of a checked file: the Lean file in the directory, checked by `lake lean`
under the time limit (its memory is the caller's to limit: Lean reserves more address space than
`ulimit -v` allows); a line for each certificate, whether Lean accepts it and the axioms it rests on,
and what each step took. -/
def certifyFile (c : Checked) (setup : Setup) (base : String) (leanTime : Nat) (measure : Bool)
    (proved : Option (List String)) : IO (List String × Bool) := do
  -- the statements the prover proved, by its lines (all of them, reusing a directory's proofs)
  let wasProved (kind ref : String) : Bool := match proved with
    | none => true
    | some ls => ls.any fun l => l.startsWith s!"{ref}: {if kind == "theorem" then "proved (" else "admitted (owes"}"
  let ((), st) ← (certifyAll c wasProved).run {} |>.run setup
  let nameOf (d : String) : String := ((d.splitOn " ").drop 1).headD ""
  let file := setup.dir / s!"{base}.lean"
  -- The file is checked until Lean accepts it whole: each declaration with an error is taken out
  -- (and so, at the next check, each that used it), so that what is accepted is accepted in a unit
  -- that Lean checks cleanly; a certificate taken out is rejected, with Lean's first message.
  let mut decls := st.lean.toList
  let mut rejected : List (String × String) := []
  let mut support : List String := []
  let mut out := ""
  let mut exit : UInt32 := 1
  let mut ms := 0
  let mut rounds := 0
  for _ in [0:40] do
    rounds := rounds + 1
    let (text, spans) := layout decls (st.emitted.toList.filter fun n => decls.any (nameOf · == n))
    IO.FS.writeFile file text
    -- the whole file, as first written, is kept beside the one Lean accepts
    if rounds == 1 then IO.FS.writeFile (setup.dir / s!"{base}.all.lean") text
    let start ← IO.monoMsNow
    let r ← IO.Process.output {
      cmd := "bash"
      args := #["-c", s!"exec timeout -k 2 {leanTime} lake lean \"$0\"", file.toString] }
    ms := ms + ((← IO.monoMsNow) - start)
    out := r.stdout ++ r.stderr
    exit := r.exitCode
    if r.exitCode == 0 then break
    -- an error's kind may carry its name: `error(lean.unknownIdentifier)`
    let errs := (messages base out).filter (·.2.1.startsWith "error")
    let bad := spans.filter fun (a, b, _) => errs.any fun (l, _, _) => a ≤ l && l < b
    if bad.isEmpty then break
    for (a, b, n) in bad do
      let first := (errs.find? fun (l, _, _) => a ≤ l && l < b).map (·.2.2) |>.getD ""
      rejected := rejected ++ [(n, String.ofList (first.trimAscii.toString.toList.take 400))]
      -- a declaration of the reading or of the lemmas that Lean rejects is said, not dropped quietly
      if !st.emitted.contains n then
        support := support ++ [s!"{n}: a declaration that is not a certificate, rejected by Lean: {String.ofList (first.trimAscii.toString.toList.take 200)}"]
    decls := decls.filter fun d => !bad.any (·.2.2 == nameOf d)
  -- the time of each certificate, estimated: the check up to it, less the check up to the one before
  let mut times : List (String × Int) := []
  if exit == 0 && measure then
    let timeOf (t : String) : IO Nat := do
      let f := setup.dir / s!"{base}.prefix.lean"
      IO.FS.writeFile f t
      let mut best := 0
      for i in [0:2] do
        let s0 ← IO.monoMsNow
        let _ ← IO.Process.output {
          cmd := "bash"
          args := #["-c", s!"exec timeout -k 2 {leanTime} lake env lean \"$0\"", f.toString] }
        let t := (← IO.monoMsNow) - s0
        best := if i == 0 then t else min best t
      pure best
    let mut prefixText := header
    let mut last ← timeOf prefixText
    for d in decls do
      prefixText := prefixText ++ "\n" ++ d ++ "\n"
      if st.emitted.contains (nameOf d) then
        let t ← timeOf prefixText
        times := times ++ [(nameOf d, (t : Int) - last)]
        last := t
  let results := (st.certs.toList).map fun (n, what) =>
    let axiomsLine := (out.splitOn "\n").find? fun l => l.startsWith s!"'{n}' "
    let ax := axiomsLine.getD ""
    let (kind, verdict) :=
      if !st.emitted.contains n then
        if what.startsWith "no derivation: egglog gives none" then (Outcome.absent, "no certificate")
        else if what.startsWith "admitted" then (Outcome.admitted, "no certificate")
        else (Outcome.failed, "no certificate")
      else if let some (_, m) := rejected.find? (·.1 == n) then (Outcome.failed, s!"rejected by Lean: {m}")
      else if exit != 0 then (Outcome.failed, "not checked: Lean did not accept the rest of the file")
      else if axiomsLine.isNone then (Outcome.failed, "not checked")
      else if (ax.splitOn "sorryAx").length > 1 then (Outcome.failed, "rejected: it rests on sorry")
      else if !(standardOnly ax) then (Outcome.failed, s!"rejected: it rests on an axiom beyond Lean's standard ones ({ax.trimAscii.toString})")
      else
        let under := ((st.hyps.lookup n).getD []).map fun h => (st.hypRefs.lookup h).getD h
        (Outcome.accepted, s!"accepted by Lean ({ax.trimAscii.toString}){if under.isEmpty then "" else s!", under the admitted {", ".intercalate under}"}")
    let t := match times.lookup n with
      | some t => s!"; Lean ≈{if t < 0 then 0 else t} ms (estimated by prefix checks)"
      | none => ""
    (n, kind, s!"{n}: {verdict}; {what}{t}")
  let lines := results.map (·.2.2)
  -- the statements the prover proved, by the Lean names of their certificates
  let owners : List (String × String × List String) := c.placed.filterMap fun (sk, p) => match p with
    | .theorem t => some ("theorem", showRef (sk.name, t.law.name), [thmName sk.name t.law.name])
    -- an arrow into a free model owes its specification, which has no certificate yet
    | .defn d => if (c.specOf d).isSome && d.body.owed.isEmpty then some ("debt", showRef (sk.name, d.name), [identNth "spec" sk.name d.name 1])
      else if d.body.owed.isEmpty then none else
      some ("debt", showRef (sk.name, d.name), d.body.owed.zipIdx.map fun (_, i) => identNth "owed" sk.name d.name (i + 1))
    | .model m => some ("debt", m.name, ((c.obligations.filter (·.model == some m.name)).zipIdx.map fun (_, i) => identNth "mowed" sk.name m.name (i + 1)))
    | _ => none
  -- Each statement the prover proved is owed a certificate, which may rest only on the admitted
  -- statements its line names (none, for one proved outright).
  let verdictOf (kind : String) : String := if kind == "theorem" then "proved (" else "admitted (owes"
  let required := (proved.getD []).flatMap fun (l : String) => owners.filterMap fun ((kind, ref, ns) : String × String × List String) =>
    if l.startsWith s!"{ref}: {verdictOf kind}" then
      let allowed := match l.splitOn "; with the admitted " with
        | [_, names] => names.splitOn ", "
        | _ => []
      some (ns, allowed)
    else none
  let accepted := results.filterMap fun ((n, k, _) : String × Outcome × String) => if k == Outcome.accepted then some n else none
  -- (an admission's printed name that two admitted statements share says neither: refused)
  let labels := st.hypRefs.map (·.2)
  let ambiguous (l : String) : Bool := (labels.filter (· == l)).length > 1
  let restsOn (n : String) : List String := ((st.hyps.lookup n).getD []).map fun h =>
    let l := (st.hypRefs.lookup h).getD h
    if ambiguous l then s!"{l} (a name two admitted statements share)" else l
  let missing := required.flatMap fun (ns, allowed) =>
    ns.filter fun n => !accepted.contains n || (restsOn n).any (!allowed.contains ·)
  -- the gate: every statement with a derivation, and every one the prover proved, certified,
  -- in a file Lean accepts whole
  let ok := exit == 0 && missing.isEmpty && results.all fun ((_, k, _) : String × Outcome × String) => k != Outcome.failed
  let gate := if missing.isEmpty then [] else [s!"proved but not certified, or certified under an admission its line does not name: {", ".intercalate missing}"]
  -- a line for each statement by its source name, for the sweep of the examples
  -- one line for each name and kind: certified only if every statement of that printed name is
  -- (two may print alike, a dotted sketch name beside a dotted declaration name)
  let keys := (owners.map fun ((kind, ref, _) : String × String × List String) => (kind, ref)).eraseDups
  let statements := keys.map fun (kind, ref) =>
    let ns := (owners.filter fun ((k, r, _) : String × String × List String) => k == kind && r == ref).flatMap (·.2.2)
    match ns.find? (!accepted.contains ·) with
    | none =>
      let under := (ns.flatMap restsOn).eraseDups
      if under.isEmpty then s!"statement {kind} {ref}: certified"
      else s!"statement {kind} {ref}: certified, under the admitted {", ".intercalate under}"
    | some n => match results.find? (·.1 == n) with
      | some (_, _, line) => s!"statement {kind} {ref}: not certified: {String.ofList (line.toList.take 400)}"
      | none => s!"statement {kind} {ref}: not certified: {n} has no certificate"
  pure (lines ++ st.notes.toList ++ support ++ gate ++ statements ++ [s!"lake lean {file}: exit {exit} after {rounds} checks, {ms} ms"], ok)
where
  /-- The text of the file, and the lines of each declaration. -/
  layout (decls : List String) (certs : List String) : String × List (Nat × Nat × String) := Id.run do
    let mut text := header
    let mut spans : List (Nat × Nat × String) := []
    for d in decls do
      let start := (text.splitOn "\n").length
      text := text ++ "\n" ++ d ++ "\n"
      spans := spans ++ [(start, (text.splitOn "\n").length, ((d.splitOn " ").drop 1).headD "")]
    pure (text ++ "\n" ++ "\n".intercalate (certs.map fun n => s!"#print axioms {n}") ++ "\n", spans)
  /-- Lean's messages about the file: line, kind, text (continued over the lines that follow). Lean
  names the file by its real path, which may differ from ours by a symbolic link. -/
  messages (base out : String) : List (Nat × String × String) :=
    let tagged := s!"{base}.lean:"
    ((out.splitOn "\n").foldl (fun (acc : Array (Nat × String × String)) m =>
      match m.splitOn tagged with
      | [_, rest] => match rest.splitOn ":" with
        | ln :: _ :: kind :: more =>
          match ln.toNat? with
          | some n => acc.push (n, kind.trimAscii.toString, ":".intercalate more)
          | none => acc
        | _ => acc
      | _ => match acc.back? with
        | some (n, k, t) => if t.length < 600 then acc.pop.push (n, k, t ++ " " ++ m.trimAscii.toString) else acc
        | none => acc) #[]).toList
  /-- The axioms of a `#print axioms` line are among propext, Quot.sound and Classical.choice. -/
  standardOnly (line : String) : Bool :=
    if (line.splitOn "does not depend on any axioms").length > 1 then true else
    match (line.splitOn "[").getD 1 "" |>.splitOn "]" with
    | inside :: _ => (inside.splitOn ",").all fun a => ["propext", "Quot.sound", "Classical.choice"].contains a.trimAscii.toString
    | [] => false

end Lawvere.Lang.Certify
