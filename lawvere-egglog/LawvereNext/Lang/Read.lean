import LawvereNext.Lang.Syntax

/-!
# The reader, second half: S-expressions to the raw syntax

One function per syntactic class. An error names the form that was expected or is malformed,
and the position of the offending expression.
-/

namespace Lawvere.Lang

/-- The forms of a syntactic class: each head with its shape. -/
abbrev Forms := List (String × String)

def obForms : Forms :=
  [("record", "(record (l A) …)"), ("variant", "(variant (l A) …)"), ("tuple", "(tuple A …)"),
   ("=>", "(=> P B)"), ("lim", "(lim D)"), ("colim", "(colim D)"), ("", "(T A …) with T a data type")]

def diaForms : Forms :=
  [("diagram", "(diagram (vertex l A) … (edge s t f) …)")]

def arForms : Forms :=
  [("seq", "(seq f …)"), ("proj", "(proj l)"), ("inj", "(inj l)"), ("tupling", "(tupling (l f) …)"),
   ("cases", "(cases (l f) …)"), ("from", "(from A f)"), ("to", "(to B f)"),
   ("fold", "(fold D (c f) …) or (fold T a)"), ("map", "(map T f …)"),
   ("at", "(at M f) or (at ((s e) …) d)"), ("run", "(run f)"), ("sub", "(sub u f)"), ("curry", "(curry f)"),
   ("leg", "(leg D l)"), ("coleg", "(coleg D l)"), ("mediate", "(mediate (cone D (l f) …)) or (mediate (cocone D (l f) …))"),
   ("split", "(split f)")]

def itemForms : Forms :=
  [("ob", "(ob o …)"), ("ar", "(ar s (-> A B))"), ("law", "(law n (= f g)) or (law n (-> A B) (= f g))"),
   ("alias", "(alias N A)"), ("def", "(def d (-> A B) f), with (X …) then (in E) after d, as needed"),
   ("data", "(data D (free S (p A) …) (at s)) or (data D (free S (p A) …) (at (s N) …))"),
   ("theorem", "(theorem n (= f g …)), with both or norule after n, then (X …), then (-> A B), as needed"),
   ("admit", "(admit n)"), ("dia", "(dia D (vertex l A) … (edge s t f) …)"),
   ("realises", "(realises n (code c) (meaning f) (input a) (output b)), with (-> A B) after n as needed"),
   ("project", "(project n (use r …) (rep T R (read a) (store s)))")]

def declForms : Forms :=
  [("sketch", "(sketch S item …)"), ("extend", "(extend S' S item …)"), ("over", "(over S item …)"),
   ("data", "(data T (X …) A)"), ("host", "(host S (ob o HostType) … (ar s hostEntry) …)"),
   ("model", "(model M (-> S T) (ob o A) … (ar s f) …), with (in E) after M if its arrows are in a context"),
   ("eval", "(eval S f)"), ("test", "(test M law f)")]

/-- The error for an expression that is not of the class `what`: a malformed form of the class
when its head is one of the class's, and otherwise what the class offers. -/
def bad {α : Type} (x : SExp) (what : String) (atoms : List String) (forms : Forms) : Except ReadError α :=
  let known := match x with
    | .list _ (.atom _ h :: _) => (forms.lookup h).map fun shape => s!"malformed {h}: expected {shape}"
    | _ => none
  let offered := ", ".intercalate (atoms ++ forms.map (·.2))
  throw ⟨x.pos, s!"{known.getD s!"expected {what}: {offered}"}; found {x.show}"⟩

/-- A name: an atom with no dot at either end, since `.l` and `l.` are the projection and the
injection at `l`. -/
def readName (what : String) : SExp → Except ReadError Name
  | x@(.atom _ s) =>
    if s.startsWith "." || s.endsWith "." then bad x what ["a name without a dot at either end"] []
    else pure s
  | x => bad x what ["a name"] []

/-- A label: a name, or a numeral, which is the name of its value. -/
def readLabel : SExp → Except ReadError Name
  | .num _ n => pure (toString n)
  | x => readName "a label" x

/-- The entries `(l x)` of a row, as written. -/
def readRow {α : Type} (readEntry : SExp → Except ReadError α) (xs : List SExp) :
    Except ReadError (List (Name × α)) :=
  xs.mapM fun
    | .list _ [l, x] => do pure (← readLabel l, ← readEntry x)
    | x => bad x "an entry" ["(l …) with l a label"] []

mutual

partial def readOb : SExp → Except ReadError Ob
  | x@(.atom p _) => .name p <$> readName "an object expression" x
  | .list p (.atom _ "record" :: es) => .row p .record <$> readRow readOb es
  | .list p (.atom _ "variant" :: es) => .row p .variant <$> readRow readOb es
  | .list p (.atom _ "tuple" :: es) => .tuple p <$> es.mapM readOb
  | .list p [.atom _ "=>", a, b] => .exp p <$> readOb a <*> readOb b
  | .list p [.atom _ "lim", d] => .lim p .record <$> readDia d
  | .list p [.atom _ "colim", d] => .lim p .variant <$> readDia d
  | .list p (t@(.atom _ _) :: es@(_ :: _)) => .app p <$> readName "a data type" t <*> es.mapM readOb
  | x => bad x "an object expression" ["a name"] obForms

/-- A diagram: its name, or `(diagram item …)`. -/
partial def readDia : SExp → Except ReadError DiaRef
  | x@(.atom p _) => .name p <$> readName "a diagram name" x
  | .list p (.atom _ "diagram" :: items) => do
    let (vs, es) ← readDiaItems items
    pure (.inline p vs es)
  | x => bad x "a diagram" ["a name"] diaForms

/-- The vertices and the edges of a diagram, in the order written. -/
partial def readDiaItems (items : List SExp) :
    Except ReadError (List (Pos × Name × Ob) × List (Pos × Name × Name × Ar)) :=
  items.foldrM (init := ([], [])) fun x (vs, es) =>
    match x with
    | .list p [.atom _ "vertex", l, a] => do pure ((p, ← readLabel l, ← readOb a) :: vs, es)
    | .list p [.atom _ "edge", s, t, f] => do pure (vs, (p, ← readLabel s, ← readLabel t, ← readAr f) :: es)
    | x => bad x "an item of a diagram" ["(vertex l A)", "(edge s t f)"] []

partial def readAr : SExp → Except ReadError Ar
  | .atom p "id" => pure (.id p)
  | .atom p "ask" => pure (.ask p)
  | .atom p "ev" => pure (.ev p)
  | .num p n => pure (.lit p n)
  | x@(.atom p s) =>
    match s.toList, s.toList.reverse with
    | '.' :: l@(_ :: _), _ => .proj p <$> readLabelText x (String.ofList l)
    | _, '.' :: l@(_ :: _) => .inj p <$> readLabelText x (String.ofList l.reverse)
    | _, _ => .name p <$> readName "an arrow expression" x
  | .list p (.atom _ "seq" :: fs) => .seq p <$> fs.mapM readAr
  | .list p [.atom _ "proj", l] => .proj p <$> readLabel l
  | .list p [.atom _ "inj", l] => .inj p <$> readLabel l
  | .list p (.atom _ "tupling" :: es) => .cone p <$> readRow readAr es
  | .list p (.atom _ "cases" :: es) => .case p <$> readRow readAr es
  | .list p [.atom _ "from", a, f] => .source p <$> readOb a <*> readAr f
  | .list p [.atom _ "to", b, f] => .target p <$> readOb b <*> readAr f
  | .list p [.atom _ "fold", d, alg@(.atom _ _)] => .foldAlg p <$> readName "a data type" d <*> readAr alg
  | .list p [.atom _ "fold", d, alg@(.list _ (.atom _ h :: _))] =>
    -- One argument with the head of an arrow form is an algebra; otherwise it is a leg.
    if (arForms.lookup h).isSome then .foldAlg p <$> readName "a data type" d <*> readAr alg
    else .fold p <$> readName "a data type" d <*> readRow readAr [alg]
  | .list p (.atom _ "fold" :: d :: es) => .fold p <$> readName "a data type" d <*> readRow readAr es
  | .list p [.atom _ "map", g@(.list _ _), f] => .mapF p <$> readOb g <*> readAr f
  | .list p (.atom _ "map" :: d :: fs) => .map p <$> readName "a data type" d <*> fs.mapM readAr
  | .list p [.atom _ "at", k@(.list _ (.atom _ _ :: _)), f] => .atM p <$> readMExp k <*> readAr f
  | .list p [.atom _ "at", .list _ binds, d] => .atIn p <$> readRow pure binds <*> readName "a definition" d
  | .list p [.atom _ "at", m, f] => .along p <$> readName "a model name" m <*> readAr f
  | .list p [.atom _ "run", f] => .run p <$> readAr f
  | .list p [.atom _ "sub", u, f] => .sub p <$> readAr u <*> readAr f
  | .list p [.atom _ "curry", f] => .curry p <$> readAr f
  | .list p [.atom _ "leg", d, l] => .leg p .record <$> readDia d <*> readLabel l
  | .list p [.atom _ "coleg", d, l] => .leg p .variant <$> readDia d <*> readLabel l
  | .list p [.atom _ "mediate", .list _ (.atom _ "cone" :: d :: es)] => .mediate p .record <$> readDia d <*> readRow readAr es
  | .list p [.atom _ "mediate", .list _ (.atom _ "cocone" :: d :: es)] => .mediate p .variant <$> readDia d <*> readRow readAr es
  | .list p [.atom _ "split", f] => .split p <$> readAr f
  | .list p [.atom _ "lift", t] => .lift p <$> readAr t
  | x => bad x "an arrow expression" ["id", "ask", "ev", "a name", "a numeral", ".l", "l."] arForms
where
  /-- The label of `.l` or `l.`: the text between, a numeral being the name of its value. -/
  readLabelText (x : SExp) (l : String) : Except ReadError Name :=
    if l.all Char.isDigit then pure (toString l.toNat!)
    else if l.startsWith "." || l.endsWith "." then bad x "an arrow expression" [".l", "l."] []
    else pure l

/-- A model expression: `id`, a name, `(T A …)`, or `(seq M … K)`. -/
partial def readMExp : SExp → Except ReadError MExp
  | .atom p "id" => pure (.generic p)
  | x@(.atom p _) => .name p <$> readName "a model expression" x
  | .list p (.atom _ "seq" :: ks@(_ :: _)) => .seq p <$> ks.mapM readMExp
  | .list p (t@(.atom _ _) :: es) => .app p <$> readName "a data type" t <*> es.mapM readOb
  | x => bad x "a model expression" ["id", "a model name"] [("seq", "(seq M … K)"), ("", "(T A …) with T a data type free on a sketch")]

end

def readEnds (item : String) : SExp → Except ReadError (Ob × Ob)
  | .list _ [.atom _ "->", a, b] => do pure (← readOb a, ← readOb b)
  | x => bad x s!"the type of {item}" ["(-> A B)"] []

/-- A declared arrow name: `id`, `ask` and `ev` are forms and cannot be declared. -/
def readArName (x : SExp) : Except ReadError Name := do
  let n ← readName "an arrow name" x
  if ["id", "ask", "ev"].contains n then bad x "an arrow name" ["a name other than id, ask and ev, which are forms"] []
  else pure n

/-- The object variables that a definition or a theorem lists. -/
def readVars : SExp → Except ReadError (List Name)
  | .list _ xs => xs.mapM (readName "an object variable")
  | x => bad x "a list of object variables" ["(X …)"] []

/-- A list of object variables is any list that is not a type or a context. -/
def isVars : SExp → Bool
  | .list _ (.atom _ "->" :: _) | .list _ (.atom _ "in" :: _) => false
  | .list _ _ => true
  | _ => false

/-- A theorem after its name: how it is used as a rule, its object variables and its ends if
given, and the equation. -/
def readTheorem (p : Pos) (n : Name) (x : SExp) : List SExp → Except ReadError Item
  | .atom _ "both" :: rest => vars .both rest
  | .atom _ "norule" :: rest => vars .norule rest
  | rest => vars .forward rest
where
  vars (mode : RuleMode) : List SExp → Except ReadError Item
    | xs :: rest@(_ :: _) => if isVars xs then do body mode (← readVars xs) rest else body mode [] (xs :: rest)
    | rest => body mode [] rest
  body (mode : RuleMode) (vs : List Name) : List SExp → Except ReadError Item
    | [.list _ (.atom _ "=" :: sides@(_ :: _ :: _))] => do pure (.theorem p n mode vs none (← sides.mapM readAr))
    | [t, .list _ (.atom _ "=" :: sides@(_ :: _ :: _))] => do
      pure (.theorem p n mode vs (some (← readEnds "a theorem" t)) (← sides.mapM readAr))
    | _ => bad x "an item of a sketch" [] itemForms

/-- A definition after its name: object variables if listed, its context if given, its type and
its body. -/
def readDefn (p : Pos) (x : SExp) (n : Name) : List SExp → Except ReadError Item
  | vs :: rest@(_ :: _ :: _) =>
    if isVars vs then do context (← readVars vs) rest else context [] (vs :: rest)
  | rest => context [] rest
where
  context (vs : List Name) : List SExp → Except ReadError Item
    | .list _ [.atom _ "in", e] :: rest => do typed vs (some (← readOb e)) rest
    | rest => typed vs none rest
  typed (vs : List Name) (ctx : Option Ob) : List SExp → Except ReadError Item
    | [t, f] => do
      let (a, b) ← readEnds "a definition" t
      pure (.defn p n vs ctx a b (← readAr f))
    | _ => bad x "an item of a sketch" [] itemForms

/-- The items of one form: `(ob a b)` declares two object symbols. -/
def readItem : SExp → Except ReadError (List Item)
  | x@(.list p (.atom _ "theorem" :: n :: rest)) => do
    pure [← readTheorem p (← readName "a theorem name" n) x rest]
  | .list p [.atom _ "admit", n] => do pure [.admit p (← readName "a theorem or definition name" n)]
  | .list p [.atom _ "realises", n, .list _ [.atom _ "code", c], .list _ [.atom _ "meaning", f],
      .list _ [.atom _ "input", a], .list _ [.atom _ "output", b]] => do
    pure [.realises p (← readName "a realisation name" n) none (← readAr c) (← readAr f) (← readAr a) (← readAr b)]
  | .list p [.atom _ "project", n, .list _ (.atom _ "use" :: uses), .list _ [.atom _ "rep", t, r, .list _ [.atom _ "read", a], .list _ [.atom _ "store", s]]] => do
    pure [.project p (← readName "a projection name" n) (← uses.mapM (readName "a realisation name")) (← readOb t) (← readOb r) (← readAr a) (← readAr s)]
  | .list p [.atom _ "realises", n, t, .list _ [.atom _ "code", c], .list _ [.atom _ "meaning", f],
      .list _ [.atom _ "input", a], .list _ [.atom _ "output", b]] => do
    pure [.realises p (← readName "a realisation name" n) (some (← readEnds "a realisation" t)) (← readAr c) (← readAr f) (← readAr a) (← readAr b)]
  | .list p (.atom _ "dia" :: n :: items) => do
    let (vs, es) ← readDiaItems items
    pure [.dia p (← readName "a diagram name" n) vs es]
  | .list _ (.atom _ "ob" :: ns@(_ :: _)) => ns.mapM fun n => .ob n.pos <$> readName "an object name" n
  | .list p [.atom _ "ar", n, t] => do
    let (a, b) ← readEnds "an arrow symbol" t
    pure [.ar p (← readArName n) a b]
  | .list p [.atom _ "law", n, .list _ [.atom _ "=", f, g]] => do
    pure [.law p (← readName "a law name" n) none (← readAr f) (← readAr g)]
  | .list p [.atom _ "law", n, t, .list _ [.atom _ "=", f, g]] => do
    pure [.law p (← readName "a law name" n) (some (← readEnds "a law" t)) (← readAr f) (← readAr g)]
  | .list p [.atom _ "alias", n, a] => do pure [.alias p (← readName "an alias name" n) (← readOb a)]
  | x@(.list p (.atom _ "def" :: n :: rest@(_ :: _ :: _))) | x@(.list p (.atom _ "ar" :: n :: rest@(_ :: _ :: _))) => do
    pure [← readDefn p x (← readArName n) rest]
  | .list p [.atom _ "data", n, .list _ (.atom _ "free" :: f :: params), .list _ (.atom _ "at" :: sorts@(_ :: _))] => do
    let n ← readName "a data type name" n
    let sorts ← sorts.mapM fun
      | .list _ [s, o] => do pure (← readName "a sort" s, ← readName "an object name" o)
      | s => do pure (← readName "a sort" s, n)
    pure [.data p n (← readName "a sketch name" f) (← readRow readOb params) sorts]
  | x => bad x "an item of a sketch" [] itemForms

/-- The bindings of a host or a morphism: those of object symbols, then those of arrow symbols. -/
def readBindings {α β : Type} (readObImage : SExp → Except ReadError α) (readArImage : SExp → Except ReadError β)
    (xs : List SExp) : Except ReadError (List (Binding α) × List (Binding β)) :=
  xs.foldrM (init := ([], [])) fun x (obs, ars) =>
    match x with
    | .list p [.atom _ "ob", o, a] => do pure (⟨p, ← readName "an object symbol" o, ← readObImage a⟩ :: obs, ars)
    | .list p [.atom _ "ar", s, f] => do pure (obs, ⟨p, ← readName "an arrow symbol" s, ← readArImage f⟩ :: ars)
    | x => bad x "a binding" ["(ob o …)", "(ar s …)"] []

/-- The name of a host type or a host entry; a numeral is the entry of that name. -/
def readHostName : SExp → Except ReadError Name
  | .num _ n => pure (toString n)
  | x => readName "a name of the host" x

/-- A model after its name: its context if given, its ends and its bindings. -/
def readModel (p : Pos) (x : SExp) (n : Name) : List SExp → Except ReadError Decl
  | .list _ [.atom _ "in", e] :: rest => do ends (some (← readOb e)) rest
  | rest => ends none rest
where
  ends (ctx : Option Ob) : List SExp → Except ReadError Decl
    | .list _ [.atom _ "->", s, t] :: bindings => do
      let (obs, ars) ← readBindings readOb readAr bindings
      pure (.model p n ctx (← readName "a sketch name" s) (← readName "a sketch name" t) obs ars)
    | _ => bad x "a declaration" [] declForms

def readDecl : SExp → Except ReadError Decl
  | .list p (.atom _ "sketch" :: n :: items) => do
    pure (.sketch p (← readName "a sketch name" n) (← items.mapM readItem).flatten)
  | .list p (.atom _ "extend" :: n :: base :: items) => do
    pure (.extend p (← readName "a sketch name" n) (← readName "a sketch name" base) (← items.mapM readItem).flatten)
  | .list p (.atom _ "over" :: n :: items) => do
    pure (.over p (← readName "a sketch name" n) (← items.mapM readItem).flatten)
  | .list p (.atom _ "host" :: n :: bindings) => do
    let (obs, ars) ← readBindings readHostName readHostName bindings
    pure (.host p (← readName "a sketch name" n) obs ars)
  -- `morphism` is another name for `model`.
  | x@(.list p (.atom _ "model" :: n :: rest)) | x@(.list p (.atom _ "morphism" :: n :: rest)) => do
    readModel p x (← readName "a model name" n) rest
  | .list p [.atom _ "data", n, params, .list _ (.atom _ "free" :: f :: binds)] => do
    pure (.dataFree p (← readName "a data type name" n) (← readVars params) (← readName "a sketch name" f) (← readRow readOb binds))
  | .list p [.atom _ "data", n, params, body] => do
    pure (.data p (← readName "a data type name" n) (← readVars params) (← readOb body))
  -- An item at the top level is over the sketch with the empty name.
  | x@(.list p (.atom _ "def" :: _)) | x@(.list p (.atom _ "theorem" :: _)) | x@(.list p (.atom _ "alias" :: _))
  | x@(.list p (.atom _ "admit" :: _)) | x@(.list p (.atom _ "ar" :: _ :: _ :: _ :: _)) | x@(.list p (.atom _ "dia" :: _)) => do
    pure (.over p "" (← readItem x))
  | .list p [.atom _ "functor", n, .list _ [.atom _ "->", c, d], f] => do
    pure (.functor p (← readName "a functor name" n) (← readName "a category" c) (← readName "a category" d) (← readOb f))
  | .list p [.atom _ "eval", s, f] => do pure (.eval p (← readName "a sketch name" s) (← readAr f))
  | .list p [.atom _ "test", m, l, f] => do
    pure (.test p (← readName "a model name" m) (← readName "a law name" l) (← readAr f))
  | x => bad x "a declaration" [] declForms

/-- Source text to its declarations. -/
def readDecls (src : String) : Except ReadError (List Decl) := do
  (← readSExps src).mapM readDecl

end Lawvere.Lang
