import LawvereNext.Lang.Value

/-!
# Obligations, and what a checked file is

An obligation is what checking does not decide, as data: a law of a sketch, read at a model.
Its two sides are arrow expressions of one hosted sketch, the translations of the law's sides
along the model. Its status says what has been done about it; today the only thing that can
be done is to test it on samples, which is not a proof.
-/

namespace Lawvere.Lang

inductive Status where
  | untested
  | holds (samples : Nat)
  /-- The first sample at which the two sides differ, with their values there. -/
  | fails (sample left right : Value)
  /-- The evaluator stopped on a side: a fault of the implementation, not of the model. -/
  | stuck (sample : Value) (why : String)
  /-- The values are of a colimit with edges: representatives, which samples do not compare. -/
  | quotient

/-- The law `law` of the sketch `of`, owed by the model `model`, a morphism from `of` into the
hosted sketch `host`; or, with no model, a law that `of` states of its own host (`host` is then
`of`). The sides are the law's sides translated: arrows of `host` from `src` to `tgt`. -/
structure Obligation where
  model : Option Name
  law : Name
  of : Name
  host : Name
  src : Ty
  tgt : Ty
  lhs : Tm Ty
  rhs : Tm Ty
  status : Status := .untested

/-- An item whose value is asked for: a closed arrow of a hosted sketch, or the two sides of an
obligation at a sample, a closed arrow into the obligation's source. -/
inductive Run where
  | value (sketch : Name) (f : Tm Ty)
  | test (obligation : Obligation) (sample : Tm Ty)

/-- What checking a file gives, and the environment each declaration is checked in. -/
structure Checked where
  datas : List PData := []
  fdatas : List FData := []
  sketches : List Sketch := []
  morphisms : List Morphism := []
  obligations : List Obligation := []
  runs : List Run := []
  /-- The sketches a functor `(free S p)` of a file of the formal kernel is free on: a model of one of
  them between sketches owes its laws to the prover, as one a data type is free on does. -/
  freeOn : List Name := []

def Checked.sketch? (c : Checked) (n : Name) : Option Sketch := c.sketches.find? (·.name == n)

def Obligation.subject (o : Obligation) : String :=
  s!"the law {o.law} of {o.of} at {o.model.getD "its host"}"

def Obligation.show (o : Obligation) : String :=
  match o.status with
  | .untested =>
    s!"; not decided: {o.subject}: {form "=" [o.lhs.show, o.rhs.show]} : {showEnds o.src.show o.tgt.show}"
  | .holds 0 => s!"; not tested, its source has no samples: {o.subject}"
  | .holds n => s!"; holds on {n} samples: {o.subject}"
  | .fails v l r => s!"; fails: {o.subject}, at {v.show}: left {l.show}, right {r.show}"
  | .stuck v why => s!"; not evaluated: {o.subject}, at {v.show}: {why}"
  | .quotient => s!"; not tested: {o.subject}: its values are of a colimit with edges, which samples do not compare"

/-- The checked declarations in canonical source form, then what is not decided: each law as
stated, and each law at each model. -/
def Checked.show (c : Checked) : String :=
  let stated := c.sketches.flatMap fun s => (s.laws.drop s.inheritedLaws).map fun l =>
    s!"; not decided: the law {l.name} of {s.name} is stated, not proved"
  "\n".intercalate (c.datas.map PData.show ++ c.fdatas.map FData.show ++ c.sketches.map Sketch.show ++ c.morphisms.map Morphism.show ++ stated
    ++ c.obligations.map Obligation.show)

end Lawvere.Lang
