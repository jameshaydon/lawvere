/-!
# The reader, first half: source text to S-expressions

Atoms, numerals, strings, parenthesised lists and line comments (from a semicolon to the end of
the line), each with the position of its first character. Nothing here knows the language.
-/

namespace Lawvere.Lang

/-- A position in the source text: line and column, both from 1. -/
structure Pos where
  line : Nat
  col : Nat
deriving Inhabited, BEq

def Pos.show (p : Pos) : String := s!"{p.line}:{p.col}"

inductive SExp where
  | atom (p : Pos) (s : String)
  | num (p : Pos) (n : Nat)
  | str (p : Pos) (s : String)
  | list (p : Pos) (xs : List SExp)
deriving Inhabited

def SExp.pos : SExp → Pos
  | .atom p _ | .num p _ | .str p _ | .list p _ => p

partial def SExp.show : SExp → String
  | .atom _ s => s
  | .num _ n => toString n
  | .str _ s => s.quote
  | .list _ xs => "(" ++ " ".intercalate (xs.map SExp.show) ++ ")"

/-- An error of the reader: where, and what is wrong there. -/
structure ReadError where
  pos : Pos
  msg : String
deriving Inhabited

inductive Token where
  | opening
  | closing
  | atom (s : String)
  | str (s : String)

private def isAtomChar (c : Char) : Bool :=
  !(c.isWhitespace || c == '(' || c == ')' || c == '"' || c == ';')

private def advance (p : Pos) (c : Char) : Pos :=
  if c == '\n' then ⟨p.line + 1, 1⟩ else ⟨p.line, p.col + 1⟩

/-- The rest of a string literal, after its opening quote at `start`. -/
private partial def stringLit (start : Pos) (cs : List Char) (p : Pos) (acc : List Char) :
    Except ReadError (String × List Char × Pos) :=
  match cs with
  | [] => throw ⟨start, "this string is never closed"⟩
  | '"' :: cs => pure (String.ofList acc.reverse, cs, advance p '"')
  | '\\' :: c :: cs => stringLit start cs (advance (advance p '\\') c) ((if c == 'n' then '\n' else c) :: acc)
  | c :: cs => stringLit start cs (advance p c) (c :: acc)

partial def tokens (cs : List Char) (p : Pos) (acc : List (Pos × Token)) :
    Except ReadError (List (Pos × Token)) :=
  match cs with
  | [] => pure acc.reverse
  | '(' :: cs => tokens cs (advance p '(') ((p, .opening) :: acc)
  | ')' :: cs => tokens cs (advance p ')') ((p, .closing) :: acc)
  | ';' :: cs => tokens (cs.dropWhile (· != '\n')) p acc
  | '"' :: cs => do
    let (s, cs, q) ← stringLit p cs (advance p '"') []
    tokens cs q ((p, .str s) :: acc)
  | c :: cs =>
    if c.isWhitespace then tokens cs (advance p c) acc
    else
      let (a, rest) := (c :: cs).span isAtomChar
      tokens rest ⟨p.line, p.col + a.length⟩ ((p, .atom (String.ofList a)) :: acc)

/-- The expressions up to the parenthesis closing the one opened at `opened`, or up to the end of
the text when none is open; with the tokens that follow. -/
partial def parseSeq (ts : List (Pos × Token)) (opened : Option Pos) (acc : List SExp) :
    Except ReadError (List SExp × List (Pos × Token)) :=
  match ts, opened with
  | [], none => pure (acc.reverse, [])
  | [], some p => throw ⟨p, "this parenthesis is never closed"⟩
  | (_, .closing) :: ts, some _ => pure (acc.reverse, ts)
  | (p, .closing) :: _, none => throw ⟨p, "this closing parenthesis has no opening one"⟩
  | (p, .opening) :: ts, _ => do
    let (xs, ts) ← parseSeq ts (some p) []
    parseSeq ts opened (.list p xs :: acc)
  | (p, .atom s) :: ts, _ =>
    parseSeq ts opened ((if s.all Char.isDigit then .num p s.toNat! else .atom p s) :: acc)
  | (p, .str s) :: ts, _ => parseSeq ts opened (.str p s :: acc)

/-- Source text to its S-expressions. -/
def readSExps (src : String) : Except ReadError (List SExp) := do
  let ts ← tokens src.toList ⟨1, 1⟩ []
  let (xs, _) ← parseSeq ts none []
  pure xs

end Lawvere.Lang
