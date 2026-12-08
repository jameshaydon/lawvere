import LawvereNext.Lang.Read
import LawvereNext.Lang.Obligation

/-!
# Errors

What the tool reports, as data: an error of the reader, or of the checker with the declaration,
the sub-expression in source form, and the problem; and how each is printed. Object expressions
in a message are in source form, with `_` for a part not determined when the error was found.
-/

namespace Lawvere.Lang

inductive End where
  | source
  | target

def End.show : End → String
  | .source => "source"
  | .target => "target"

def End.other : End → End
  | .source => .target
  | .target => .source

inductive Problem where
  | unknownObject (n : Name)
  | unknownArrow (n : Name)
  | unknownSketch (n : Name)
  | redeclared (kind : String) (n : Name)
  | duplicateLabel (l : Name)
  | notOver
  /-- The end required where the expression stands, and the end it has. -/
  | mismatch (e : End) (expected found : PTy)
  /-- A projection at a label its source lacks; an injection at one its target lacks. -/
  | noLabel (e : End) (l : Name) (whole : PTy)
  /-- An end that must be a record, or a variant, and is not. -/
  | wrongShape (e : End) (wanted : Former) (found : PTy)
  /-- A cone against its target, a case against its source: labels of the row that have no leg,
  and legs at labels the row lacks. -/
  | labels (e : End) (missing extra : List Name) (whole : PTy)
  | lawEnds (lhsSrc lhsTgt rhsSrc rhsTgt : PTy)
  | undetermined (e : End)
  | unknownMorphism (n : Name)
  | unknownLaw (model law : Name)
  /-- A fold out of an object that no data type of the sketch defines. -/
  | unknownData (n : Name)
  | unknownHost (kind : String) (n : Name) (known : List Name)
  /-- A symbol whose type, read at the host, is not that of the entry it is bound to. -/
  | hostType (s : Name) (a b : Ty) (entry : Name) (ea eb : Ty)
  /-- The symbols of a kind that a host or a morphism leaves without a binding, and the bindings
  of names that are not such symbols. -/
  | bindings (kind : String) (sketch : Name) (missing extra : List Name)
  | notHosted (n : Name) (why : String)
  | notPlain (n : Name)
  | wrongTarget (m tgt here : Name)
  | dataLaws (free : Name) (laws : List Name)
  | dataTarget (c : Name) (cod : Ty) (free : Name)
  | dataSorts (free : Name) (missing extra : List Name)
  | foldLegs (d : Name) (missing extra : List Name)
  /-- A name or a numeral with several declarations, where its ends fit none of them, or more
  than one. -/
  | choice (fits : Bool) (a b : PTy) (candidates : List (Ty × Ty))
  | numeral
  | unknownTheorem (n : Name)
  | dataArity (n : Name) (params given : Nat)
  | dataBody (n : Name)
  | dataRecursion (n : Name)
  /-- A name of a context used in another one. -/
  | wrongContext (n : Name) (declared here : PTy)
  /-- A definition named in a model written in place: none, or several. -/
  | unknownDefinition (n : Name) (homes : List Name)
  /-- A binding of a model written in place that is not a symbol of its source. -/
  | notSymbol (x src : Name)
  | extendNotPlain (n : Name)
  /-- A symbol of the source of a model in place, not listed, that this sketch does not have
  from it. -/
  | notInherited (x src here : Name)
  | underExp (n : Name)
  | paramUnderExp (n : Name)
  | notExtend
  /-- What is not in the prototype. -/
  | unsupported (what : String)
  | unknownDiagram (n : Name)
  /-- A diagram, a cone or a split that is not well formed: the lines of the message. -/
  | diagram (lines : List String)
  /-- What the checker of the formal kernel refuses: the lines of the message. -/
  | formal (lines : List String)

/-- Which declaration, which sub-expression (in source form), and what is wrong. -/
structure CheckError where
  pos : Pos
  decl : String
  sub : Option String
  problem : Problem

inductive Error where
  | read (e : ReadError)
  | check (e : CheckError)

instance : Inhabited Error := ⟨.read default⟩

private def names (ls : List Name) : String := ", ".intercalate ls

/-- For two records or two variants: the labels that only one of them has. -/
private def labelDiff : PTy → PTy → List String
  | .row k r, .row k' s =>
    let only (what : String) (r s : List (Name × PTy)) :=
      match (r.map (·.1)).filter fun l => (s.lookup l).isNone with
      | [] => []
      | ls => [s!"only in the {what}: {names ls}"]
    if k == k' then only "expected" r s ++ only "found" s r else []
  | _, _ => []

def Problem.show : Problem → List String
  | .unknownObject n =>
    [s!"unknown object {n}: not an object symbol or an alias of this sketch, a listed object variable, or a data type"]
  | .unknownArrow n => [s!"unknown arrow {n}: neither an arrow symbol nor an earlier definition of this sketch"]
  | .unknownSketch n => [s!"unknown sketch {n}"]
  | .redeclared kind n => [s!"the {kind} {n} is already declared"]
  | .duplicateLabel l => [s!"the label {l} occurs twice"]
  | .notOver => ["only alias, dia, def, data, theorem and admit may be added over a sketch"]
  | .unknownTheorem n => [s!"no theorem or definition {n} of this sketch is stated before"]
  | .dataArity n params given => [s!"the data type {n} has {params} parameters, and is given {given}"]
  | .dataBody n => [s!"the body of the data type {n} must be a variant: its alternatives are the constructors"]
  | .wrongContext n declared here =>
    [s!"{n} is in the context {declared.show}, and is used in the context {here.show}",
     "a name of another context is reindexed into this one by (sub u f)"]
  | .unknownDefinition n [] => [s!"no sketch defines {n}"]
  | .unknownDefinition n homes => [s!"several sketches define {n}: {names homes}; write S.{n}"]
  | .notSymbol x src => [s!"{x} is not a symbol of {src}, the sketch the definition is over"]
  | .extendNotPlain n => [s!"the sketch {n} has laws, a host or data types: only a sketch of symbols is extended"]
  | .notExtend => ["an extension adds object and arrow symbols and aliases: definitions go in (over S …)"]
  | .unsupported what => [what]
  | .unknownDiagram n => [s!"unknown diagram {n}: no dia of this sketch, the sketch it extends or the top level"]
  | .diagram lines => lines
  | .formal lines => lines
  | .notInherited x src here =>
    [s!"{x}, a symbol of {src}, is not listed and {here} does not have it from {src}: bind it, as ({x} …)"]
  | .underExp n => [s!"the data type {n} occurs in its own body under an exponential: a data type is strictly positive"]
  | .paramUnderExp n => [s!"a parameter of the data type {n} occurs under an exponential: functions kept in data are not in the prototype"]
  | .dataRecursion n => [s!"the data type {n} may occur in its own body only at its parameters, as listed"]
  | .mismatch e expected found =>
    [s!"expected {e.show}: {expected.show}", s!"found {e.show}:    {found.show}"] ++ labelDiff expected found
  | .noLabel .source l whole => [s!"the source has no field {l}", s!"source: {whole.show}"]
  | .noLabel .target l whole => [s!"the target has no alternative {l}", s!"target: {whole.show}"]
  | .wrongShape e wanted found => [s!"the {e.show} must be a {wanted.show}", s!"{e.show}: {found.show}"]
  | .labels e missing extra whole =>
    let what := match e with
      | .source => "a case has one leg for each alternative of its source"
      | .target => "a cone has one leg for each field of its target"
    [what, s!"{e.show}: {whole.show}"]
      ++ (if missing.isEmpty then [] else [s!"no leg at: {names missing}"])
      ++ (if extra.isEmpty then [] else [s!"legs at labels the {e.show} lacks: {names extra}"])
  | .lawEnds a b c d =>
    ["the two sides of a law must have one type", s!"left:  {showEnds a.show b.show}",
     s!"right: {showEnds c.show d.show}"]
  | .undetermined .source => ["its source cannot be determined: give it, as (from A f)"]
  | .undetermined .target => ["its target cannot be determined: give it, as (to B f)"]
  | .unknownMorphism n => [s!"unknown model {n}"]
  | .unknownLaw m l => [s!"{m} owes no law {l}: it is not a model of a sketch with that law"]
  | .unknownData n => [s!"no data type is named {n}, and none of this sketch defines an object {n}"]
  | .unknownHost kind n known => [s!"unknown host {kind} {n}", s!"the host has: {names known}"]
  | .hostType s a b entry ea eb =>
    [s!"the host entry {entry} does not have the type of {s}",
     s!"{s}, at the host: {showEnds a.show b.show}", s!"{entry}: {showEnds ea.show eb.show}"]
  | .bindings kind sketch missing extra =>
    [s!"each {kind} symbol of {sketch} is bound exactly once"]
      ++ (if missing.isEmpty then [] else [s!"not bound: {names missing}"])
      ++ (if extra.isEmpty then [] else [s!"not {kind} symbols of {sketch}: {names extra}"])
  | .notHosted n why => [s!"the sketch {n} has no host", why]
  | .notPlain n =>
    [s!"the sketch {n} has a host or data types",
     "the source of a model has neither: numerals, constructors and folds have no image"]
  | .wrongTarget m tgt here => [s!"the model {m} goes into {tgt}, and this is an expression of {here}"]
  | .dataLaws free laws =>
    ["a data type is free on a sketch without laws", s!"{free} has: {names laws}"]
  | .dataTarget c cod free =>
    [s!"the constructor {c} of {free} has target {cod.show}",
     "the target of a constructor is a sort that the data type defines, not a parameter or an expression"]
  | .dataSorts free missing extra =>
    [s!"each sort of {free} that is not a parameter is given the object it defines, once"]
      ++ (if missing.isEmpty then [] else [s!"not given: {names missing}"])
      ++ (if extra.isEmpty then [] else [s!"not such sorts of {free}: {names extra}"])
  | .foldLegs d missing extra =>
    [s!"a fold has one leg for each constructor of {d}"]
      ++ (if missing.isEmpty then [] else [s!"no leg at: {names missing}"])
      ++ (if extra.isEmpty then [] else [s!"legs at names that are not constructors: {names extra}"])
  | .choice fits a b candidates =>
    [if fits then "it has several declarations, and its ends do not decide between them: give one, as (from A f) or (to B f)"
     else "it has several declarations, and none has these ends",
     s!"here: {showEnds a.show b.show}"]
      ++ candidates.map fun (dom, cod) => s!"declared: {showEnds dom.show cod.show}"
  | .numeral => ["a numeral needs an object of this sketch bound to the host type Int"]

def Error.show : Error → String
  | .read e => s!"{e.pos.show}: syntax error: {e.msg}"
  | .check e =>
    let sub := match e.sub with
      | some s => s!", at {s}"
      | none => ""
    "\n  ".intercalate (s!"{e.pos.show}: error in {e.decl}{sub}:" :: e.problem.show)

end Lawvere.Lang
