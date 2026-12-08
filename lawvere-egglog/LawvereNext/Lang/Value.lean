import LawvereNext.Lang.Core

/-!
# Values and the host

The evaluator's values are untyped: a record is its fields by label, a variant a label with a
value, a value of a data type a constructor with its argument, a value of an exponential a
closure, and the rest are values of the host. A closure keeps how the symbols of its sketch are
read: at the host of a sketch, or at a model, whose images are read in the reading around it at
the value of their context. The host table at the end is the only trusted part of the evaluator: every other arrow
is built from these by the language's own forms.
-/

namespace Lawvere.Lang

mutual

inductive Value where
  | int (n : Int)
  | record (fields : List (Name × Value))
  | variant (l : Name) (v : Value)
  | con (c : Name) (arg : Value)
  /-- The value of `(curry f)` at `arg`, in the context `ctx`, with the symbols read by `env`. -/
  | closure (env : Reading) (f : Tm Ty) (ctx arg : Value)

/-- How the arrow symbols of an expression are read. -/
inductive Reading where
  /-- At the host of the sketch, or as the constructors of its data types. -/
  | host (sketch : Name)
  /-- At a model of the sketch `src`, whose names the expression's are: each symbol is its
  image, read by `outer` in the context `ctx`, or read by `outer` when it has none. -/
  | model (src : Name) (images : List (Name × Tm Ty)) (ctx : Value) (outer : Reading)

end

instance : Inhabited Value := ⟨.record []⟩

/-- A value as printed: the fields of a record in canonical order. -/
partial def Value.show : Value → String
  | .int n => toString n
  | .record fields => form "record" (fields.map fun (l, v) => form l [v.show])
  | .variant l v => form (l ++ ".") [v.show]
  | .con c arg => form c [arg.show]
  | .closure .. => "(closure)"

partial def Value.beq : Value → Value → Bool
  | .int m, .int n => m == n
  | .record r, .record s =>
    r.length == s.length && (r.zip s).all fun ((l, v), (k, w)) => l == k && v.beq w
  | .variant l v, .variant k w | .con l v, .con k w => l == k && v.beq w
  | _, _ => false

/-- Whether a closure occurs in the value: two closures are not compared. -/
partial def Value.hasClosure : Value → Bool
  | .closure .. => true
  | .record fields => fields.any (·.2.hasClosure)
  | .variant _ v | .con _ v => v.hasClosure
  | .int _ => false

/-- The pair of a context and an input. -/
def Value.pair (e a : Value) : Value := .record [("1", e), ("2", a)]

def Value.unit : Value := .record []

/-! ## The host table -/

/-- The host types an object symbol can be bound to. -/
def hostTypes : List Name := ["Int"]

/-- An entry of the host: its name, its type over the host types, and the function. The
function is partial only on values that are not of its source type, which a checked program
never gives it. -/
structure HostEntry where
  name : Name
  dom : Ty
  cod : Ty
  fn : Value → Option Value

private def hostInt : Ty := .sym "Int"
private def hostPair : Ty := .row .record [("l", hostInt), ("r", hostInt)]
private def hostBool : Ty := .row .variant [("false", .row .record []), ("true", .row .record [])]

private def intOp (name : Name) (cod : Ty) (op : Int → Int → Value) : HostEntry :=
  ⟨name, hostPair, cod, fun
    | .record [("l", .int m), ("r", .int n)] => some (op m n)
    | _ => none⟩

private def truth (b : Bool) : Value := .variant (if b then "true" else "false") .unit

/-- The named entries: integer addition, subtraction, multiplication and order. -/
def hostTable : List HostEntry :=
  [intOp "Int.add" hostInt fun m n => .int (m + n),
   intOp "Int.sub" hostInt fun m n => .int (m - n),
   intOp "Int.mul" hostInt fun m n => .int (m * n),
   intOp "Int.le" hostBool fun m n => truth (m ≤ n)]

/-- The entry of a name: one of the table, or a numeral, the constant at that integer. -/
def hostEntry? (name : Name) : Option HostEntry :=
  if !name.isEmpty && name.all Char.isDigit then
    some ⟨name, .row .record [], hostInt, fun _ => some (.int name.toNat!)⟩
  else hostTable.find? (·.name == name)

/-- The samples of a host type that laws are tested on, in the order tried. -/
def hostSamples : Name → List Value
  | "Int" => [5, 0, 1, -1, 2, 3].map .int
  | _ => []

end Lawvere.Lang
