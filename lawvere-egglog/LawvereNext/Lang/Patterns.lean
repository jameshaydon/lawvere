import LawvereNext.Lang.Emit

/-!
# The types of the recipe's rules

Every rule the recipe writes into a theory is typed before egglog reads it, as its terms are.
A rule's terms are patterns: their variables stand for any arrow or object, so its types are
found by unification. The premises are typed first, the equations among them unified; then the
actions, with nothing the premises left open made any more definite. A union must equate arrows
of one type, a rewrite go to an arrow of its left side's type. A rule that fails is not emitted:
egglog would merely record an ill-typed term, and a rule built from one can equate arrows of
different types, which is how a false statement comes to be proved. The rule is read
back from the text the recipe wrote, so that every rule, whatever made it, is typed the same way.
-/

namespace Lawvere.Lang

/-- The unknowns of a rule's typing: those solved, and the type of each arrow variable. -/
structure PatState where
  next : Nat := 0
  solved : List (String × E) := []
  arrows : List (String × E × E) := []

abbrev PatM := StateT PatState (Except String)

/-- The term as far as its outermost variable is solved. -/
partial def walkP (e : E) : PatM E := do
  match e with
  | .var x =>
    match (← get).solved.lookup x with
    | some t => walkP t
    | none => pure e
  | _ => pure e

/-- The term with every solved variable replaced. -/
partial def resolveP (e : E) : PatM E := do
  match ← walkP e with
  | .app f args => .app f <$> args.mapM resolveP
  | e => pure e

partial def occursP (x : String) (e : E) : PatM Bool := do
  match ← walkP e with
  | .var y => pure (x == y)
  | .app _ args => args.anyM (occursP x)

/-- Make two terms equal by solving variables. -/
partial def unifyP (what : String) (a b : E) : PatM Unit := do
  match ← walkP a, ← walkP b with
  | .var x, .var y => if x == y then pure () else modify fun s => { s with solved := (x, .var y) :: s.solved }
  | .var x, t | t, .var x =>
    if ← occursP x t then throw s!"{what}: {x} would contain itself"
    else modify fun s => { s with solved := (x, t) :: s.solved }
  | .app f as, .app g bs =>
    if f == g && as.length == bs.length then (as.zip bs).forM fun (c, d) => unifyP what c d
    else throw s!"{what}: {(← resolveP a).show} is not {(← resolveP b).show}"

def freshP : PatM E := do
  let s ← get
  set { s with next := s.next + 1 }
  pure (.var s!"?{s.next}")

def patOps : TyOps PatM :=
  ⟨unifyP,
   fun x => do
     match (← get).arrows.lookup x with
     | some t => pure t
     | none => do
       let t := (← freshP, ← freshP)
       modify fun s => { s with arrows := (x, t) :: s.arrows }
       pure t,
   resolveP, freshP⟩

def typeP (sigs : List (String × Sig)) (e : E) : PatM (E × E) := e.typeWith patOps sigs

/-- The sketch and the objects of a model in a pattern: a variable must be bound by an equation
with a model term before. -/
def modelP (sigs : List (String × Sig)) (e : E) : PatM (Name × List E) := e.modelWith patOps sigs (typeP sigs)

/-- Whether a term of a pattern is a model, as far as it is solved. -/
def isModelP (e : E) : PatM Bool := do
  match ← walkP e with
  | .app f _ => pure (isModelHead f)
  | _ => pure false

/-- The objects among the constructors: a term with one of these heads is an object, not an arrow. -/
def isObjectHead (f : String) : Bool :=
  ["One", "Bool", "Prod", "Sum", "Exp", "Lim", "Colim"].contains f
    || ["T.", "O.", "V.", "G.", "Dia."].any fun (p : String) => f.startsWith p

/-- A fact of a premise or an action, typed: an equation between arrows equates their types, and
between objects (or a variable and an object) the objects; a type asserted is unified; the
arguments of a relation are typed by what each says. -/
def typeFact (sigs : List (String × Sig)) (fact : E) : PatM Unit := do
  let ty := typeP sigs
  let sameTy (what : String) (a b : E) : PatM Unit := do
    let (s, t) ← ty a
    let (s', t') ← ty b
    unifyP what s s'; unifyP what t t'
  let into (o i : E) : PatM Unit := do let (_, t) ← ty i; unifyP s!"an arrow into {o.show}" t o
  -- two models are of one sketch and at the same objects
  let sameModel (what : String) (x y : E) : PatM Unit := do
    let (s, os) ← modelP sigs x
    let (s', os') ← modelP sigs y
    unless s == s' do throw s!"{what}: a model of {s} is not one of {s'}"
    (os.zip os').forM fun (a, b) => unifyP what a b
  -- a homomorphism of models of one sketch: the identity at its parameters, `h` at its carrier
  let hom (h a b : E) : PatM Unit := do
    let (s, os) ← modelP sigs a
    let (s', os') ← modelP sigs b
    unless s == s' do throw s!"a homomorphism from a model of {s} to one of {s'}"
    let some (.model _ _ _ (some car) pars) := sigs.lookup (modelName s)
      | throw s!"the models of {s} have no homomorphisms the recipe knows"
    pars.forM fun i => unifyP "a homomorphism's parameters" (os.getD i .one) (os'.getD i .one)
    let (x, y) ← ty h
    unifyP "a homomorphism's source" x (os.getD car .one); unifyP "a homomorphism's target" y (os'.getD car .one)
  let isModelEq : PatM Bool := do
    match fact with
    | .app "=" [a, b] | .app "union" [a, b] => pure ((← isModelP a) || (← isModelP b))
    | _ => pure false
  if ← isModelEq then
    let .app _ [a, b] := fact | pure ()
    match ← walkP a, ← walkP b with
    | v@(.var _), t | t, v@(.var _) => do let _ ← modelP sigs t; unifyP "a model" v t
    | x, y => sameModel "an equation between models" x y
    return
  match fact with
  | .app "Lawful" [m] => do let _ ← modelP sigs m
  | .app "Hom" [h, a, b] | .app "HomAsk" [h, a, b] => hom h a b
  | .app "!=" [a, b] => sameTy "an inequation" a b
  | .app "=" [a, b] =>
    match ← walkP a, ← walkP b with
    | x@(.var _), y@(.var _) => unifyP "an equation" x y
    | x, y =>
      let isOb (t : E) := match t with | .app f _ => isObjectHead f | _ => false
      if isOb x || isOb y then unifyP "an equation between objects" x y
      else do
        sameTy "an equation between arrows" x y
        -- A variable equal to a term is that term, for what is typed after; unless the term holds
        -- it (an e-class may contain a term of itself), when only their types are one.
        match x, y with
        | v@(.var z), t | t, v@(.var z) => do
          unless ← occursP z t do unifyP "an equation" v t
        | _, _ => pure ()
  | .app "union" [a, b] | .app "Goal" [a, b] | .app "Ask" [a, b] | .app "Stmt" [a, b] | .app "Root" [a, b] => sameTy "a union" a b
  | .app "Ty" [f, a, b] => do
    let (s, t) ← ty f
    unifyP "a type" s a; unifyP "a type" t b
    -- the objects asserted are well formed (their diagrams' edges between their vertices)
    let _ ← ty (.app "Id" [a]); let _ ← ty (.app "Id" [b])
  | .app "Pure" [f] | .app "Var" [f] | .app "subsume" [f] => do let _ ← ty f
  | .app "NeedCov" [_] | .app "Tick" _ | .app "Proved" [] => pure ()
  | .app "UCov" [o, i] | .app "Sub" [o, i] => into o i
  | .app "SCov" [o, i, j] => do into o i; into o j
  | .app f (o :: ks) =>
    if f.startsWith "Cov." then ks.forM (into o)
    else if f.startsWith "Cone." then do let _ ← ty (.app ("Med." ++ (f.drop 5).toString) (o :: ks))
    else if f.startsWith "CoconeC." then do let _ ← ty (.app ("CoMedC." ++ (f.drop 8).toString) (o :: ks))
    else if f.startsWith "Cocone." then do let _ ← ty (.app ("CoMed." ++ (f.drop 7).toString) (o :: ks))
    else do let _ ← ty fact
  | t => do let _ ← ty t

/-- Whether an arrow is at a stage: built with At, AtR, Wk or Pre. -/
partial def E.staged : E → Bool
  | .app g xs => ["At", "AtR", "Wk", "Pre"].contains g || xs.any E.staged
  | .var _ => false

/-- The variables of the terms, as far as they are solved. -/
partial def varsP (es : List E) : PatM (List String) := do
  let rs ← es.mapM resolveP
  pure (rs.flatMap E.vars).eraseDups

/-- Type a rule: its premises, then its actions, which may not solve a variable the premises left
open (that would make the rule's conclusion hold only at some of the matches of its premises). -/
def typeRule (sigs : List (String × Sig)) (premises actions : List E) : Except String Unit := do
  -- An equation of a variable with an object (a diagram) first: what the other premises type
  -- may need it.
  let objectEq : E → Bool
    | .app "=" [.var _, .app f _] | .app "=" [.app f _, .var _] => isObjectHead f
    | _ => false
  let go : PatM Unit := do
    (premises.filter objectEq ++ premises.filter (!objectEq ·)).forM (typeFact sigs)
    let st ← get
    -- A diagram the premises match is one of the base: each arrow variable in its edges is
    -- asked to be an arrow of the base. Its rules do not hold of a diagram at a stage.
    let resolvedVar (x : String) : PatM (Option String) := do
      match ← resolveP (.var x) with
      | .var y => pure (some y)
      | _ => pure none
    let arrowVars ← st.arrows.filterMapM fun (x, _) => resolvedVar x
    let pureVars ← premises.filterMapM fun
      | .app "Pure" [.var x] => resolvedVar x
      | _ => pure none
    let rec edgesIn (e : E) : List E :=
      match e with
      | .app g xs =>
        match sigs.lookup g with
        | some (.dia d) => xs.drop d.n ++ xs.flatMap edgesIn
        | _ => xs.flatMap edgesIn
      | .var _ => []
    for prem in premises do
      for edge in edgesIn (← resolveP prem) do
        if edge.staged then throw s!"a diagram is matched with an edge at a stage, {edge.show}"
        for x in edge.vars do
          -- (an unknown the typing made, "?n", is not written in the rule)
          if arrowVars.contains x && !pureVars.contains x && !x.startsWith "?" then
            throw s!"a diagram is matched with an edge through {x}, which is not asked to be an arrow of the base"
    let opened ← varsP (premises ++ st.arrows.flatMap fun (_, a, b) => [a, b])
    actions.forM (typeFact sigs)
    let after ← get
    for x in opened do
      if (after.solved.lookup x).isSome && (st.solved.lookup x).isNone then
        throw s!"an action needs {x} to be {(← resolveP (.var x)).show}, which the premises leave open"
  let _ ← go.run {}

/-- An S-expression of egglog as a term. -/
partial def SExp.toE : SExp → Option E
  | .atom _ s => some (.var s)
  | .num _ n => some (.var (toString n))
  | .list _ (.atom _ f :: args) => do pure (.app f (← args.mapM SExp.toE))
  | .list _ [] => none
  | _ => none

/-- The head of a form of egglog that is a rule or a rewrite, read as egglog reads it (whatever
space follows it). -/
def ruleHead? (form : String) : Option String :=
  if !form.startsWith "(" then none else
  match readSExps form with
  | .ok [.list _ (.atom _ h :: _)] => if ["rule", "rewrite", "birewrite"].contains h then some h else none
  | _ => none

/-- A line of a theory that is a rule or a rewrite, typed: the reason it is ill typed, if it is. A
constructor's name and a variable are told apart as egglog does: a name applied, `(F)`, is a
constructor, a bare name a variable. -/
def checkRuleLine (sigs : List (String × Sig)) (line : String) : Option String :=
  if (ruleHead? line).isNone then none
  else
    let verdict : Except String Unit := match readSExps line with
      | .ok [.list _ (.atom _ "rule" :: .list _ prems :: .list _ acts :: _)] =>
        match prems.mapM SExp.toE, acts.mapM SExp.toE with
        | some ps, some as => typeRule sigs ps as
        | _, _ => throw "a rule that is not read back"
      | .ok [.list _ (.atom _ h :: l :: r :: _)] =>
        let rw (l r : E) := typeRule sigs [.app "=" [.var "lhs__", l]] [.app "union" [.var "lhs__", r]]
        match h, l.toE, r.toE with
        | "rewrite", some l, some r => rw l r
        | "birewrite", some l, some r => do rw l r; rw r l
        | _, _, _ => throw "a rewrite that is not read back"
      | _ => throw "a rule that is not read back"
    match verdict with
    | .ok _ => none
    | .error e => some e

/-- The top-level forms of an egglog text, each as written, without the comments and the space
between them. -/
def topForms (text : String) : List String := Id.run do
  let mut forms : Array String := #[]
  let mut cur : List Char := []
  let mut depth := 0
  let mut inStr := false
  let mut inComment := false
  for c in text.toList do
    if inComment then
      if c == '\n' then
        inComment := false
        if depth > 0 then cur := ' ' :: cur
    else if inStr then
      cur := c :: cur
      if c == '"' then inStr := false
    else if c == ';' then inComment := true
    else if depth > 0 || c == '(' then
      cur := c :: cur
      if c == '"' then inStr := true
      else if c == '(' then depth := depth + 1
      else if c == ')' then
        depth := depth - 1
        if depth == 0 then
          forms := forms.push (String.ofList cur.reverse)
          cur := []
  return forms.toList

/-- The lines with every rule typed: one that is ill typed is replaced by a comment saying why. -/
def typedLines (sigs : List (String × Sig)) (lines : List String) : List String :=
  lines.map fun l => match checkRuleLine sigs l with
    | none => l
    | some why => s!"; not emitted: an ill-typed rule ({why}): {String.ofList ((l.toList.take 120).map fun c => if c == '\n' then ' ' else c)}"

end Lawvere.Lang
