/-!
# The Lean meaning of Lawvere arrows

What a certificate is about: an object is a Lean type and an arrow a Lean function. Records are
nested products, variants nested sums (the two-point variant `false`/`true` is `Bool`), an
exponential the function type, a data type an inductive type, a colimit of a diagram with edges
a quotient and a limit a subtype. Both readings use these definitions: the reading of the source
program, which states what a certificate proves, and the reading of egglog's terms, which is
untrusted glue: a step of a derivation is accepted only when Lean checks it here.

The names are those of the prover's constructors, so that a derivation reads one to one.
-/

set_option autoImplicit false

namespace Lawvere.Cert

/-! ## Arrows -/

abbrev Idn (α : Type) : α → α := fun x => x
/-- Diagrammatic composition: `f`, then `g`. -/
abbrev Comp {α β γ : Type} (f : α → β) (g : β → γ) : α → γ := fun x => g (f x)
/-- `x`, then `f`: an arrow after a head, as the prover keeps composites. -/
abbrev App {α β γ : Type} (f : β → γ) (x : α → β) : α → γ := fun a => f (x a)
/-- The same, as a goal asks for it. -/
abbrev Ev {α β γ : Type} (f : β → γ) (x : α → β) : α → γ := App f x
abbrev Fst (α β : Type) : α × β → α := fun p => p.1
abbrev Snd (α β : Type) : α × β → β := fun p => p.2
abbrev Pair {α β γ : Type} (f : α → β) (g : α → γ) : α → β × γ := fun x => (f x, g x)
abbrev Bang (α : Type) : α → Unit := fun _ => ()
abbrev Tru : Unit → Bool := fun _ => true
abbrev Fls : Unit → Bool := fun _ => false
/-- `[true = f, false = g]` out of the Booleans. -/
abbrev CaseBool {R : Type} (f g : Unit → R) : Bool → R := fun b => cond b (f ()) (g ())
/-- The same in a context: from the pair of the context and a Boolean. -/
abbrev CaseBC {E R : Type} (f g : E × Unit → R) : E × Bool → R := fun p => cond p.2 (f (p.1, ())) (g (p.1, ()))
abbrev Inl (α β : Type) : α → α ⊕ β := Sum.inl
abbrev Inr (α β : Type) : β → α ⊕ β := Sum.inr
abbrev Case {α β R : Type} (f : α → R) (g : β → R) : α ⊕ β → R := fun s => Sum.elim f g s
abbrev CaseC {E α β R : Type} (f : E × α → R) (g : E × β → R) : E × (α ⊕ β) → R :=
  fun p => Sum.elim (fun a => f (p.1, a)) (fun b => g (p.1, b)) p.2
abbrev Absurd {R : Type} : Empty → R := fun e => nomatch e
abbrev Curry {α P B : Type} (f : α × P → B) : α → P → B := fun a p => f (a, p)
abbrev Apply (P B : Type) : (P → B) × P → B := fun q => q.1 q.2
/-- An arrow into an exponential, as the prover writes it. -/
abbrev Uncurry {α P B : Type} (f : α → P → B) : α × P → B := fun q => f q.1 q.2
/-- `s` where the test `b` is true, else `t`: arrows from one stage. -/
abbrev Ite {G R : Type} (b : G → Bool) (s t : G → R) : G → R := fun g => cond (b g) (s g) (t g)

/-! ## Arrows in a context: functions from the pair of the context and the source -/

/-- A base arrow seen in the context `E`. -/
abbrev Wkn (E α : Type) {β : Type} (f : α → β) : E × α → β := fun p => f p.2
abbrev SeqIn {E α β γ : Type} (f : E × α → β) (g : E × β → γ) : E × α → γ := fun p => g (p.1, f p)
/-- `f`, of the context `E'`, reindexed along `u`. -/
abbrev SubIn {E E' α β : Type} (u : E → E') (f : E' × α → β) : E × α → β := fun p => f (u p.1, p.2)
abbrev CurryIn {E α P B : Type} (f : E × (α × P) → B) : E × α → P → B := fun p x => f (p.1, (p.2, x))

/-! ## Diagrams, limits and colimits

A diagram is its vertex objects, a first one and the rest (a diagram with edges has a vertex), and
its edges between them by index. The legs of a cone or a cocone are taken in the same order, as
right-nested pairs. An index past the last vertex is the last one: such an index is never written,
and taking it so keeps every leg total. -/

/-- The object at the i-th vertex. -/
@[reducible] def Vtx : Type → List Type → Nat → Type
  | A, [], _ => A
  | A, _ :: _, 0 => A
  | _, B :: Bs, n + 1 => Vtx B Bs n

/-- The index of a vertex. -/
abbrev Ix (As : List Type) : Type := Fin (As.length + 1)

structure Edge (A : Type) (As : List Type) where
  s : Ix As
  t : Ix As
  f : Vtx A As s.val → Vtx A As t.val

structure Dia where
  V : Type
  Vs : List Type
  E : List (Edge V Vs)

/-- Every edge satisfies `P`. -/
@[reducible] def AllEdges {A : Type} {As : List Type} (P : Edge A As → Prop) : List (Edge A As) → Prop
  | [] => True
  | e :: es => P e ∧ AllEdges P es

theorem AllEdges.of_mem {A : Type} {As : List Type} {P : Edge A As → Prop} :
    ∀ {es : List (Edge A As)}, AllEdges P es → ∀ {e}, e ∈ es → P e
  | _ :: _, ⟨h, _⟩, _, .head _ => h
  | _ :: _, ⟨_, hs⟩, _, .tail _ m => AllEdges.of_mem hs m

/-- One arrow out of each vertex, into `Y`: the legs of a cocone. -/
@[reducible] def Colegs (Y : Type) : Type → List Type → Type
  | A, [] => A → Y
  | A, B :: Bs => (A → Y) × Colegs Y B Bs

@[reducible] def Colegs.get {Y : Type} : {A : Type} → {As : List Type} → Colegs Y A As → (i : Nat) → Vtx A As i → Y
  | _, [], g, _ => g
  | _, _ :: _, g, 0 => g.1
  | _, _ :: _, g, n + 1 => Colegs.get g.2 n

/-- One arrow into each vertex, from `X`: the legs of a cone. -/
@[reducible] def Legs (X : Type) : Type → List Type → Type
  | A, [] => X → A
  | A, B :: Bs => (X → A) × Legs X B Bs

@[reducible] def Legs.get {X : Type} : {A : Type} → {As : List Type} → Legs X A As → (i : Nat) → X → Vtx A As i
  | _, [], g, _ => g
  | _, _ :: _, g, 0 => g.1
  | _, _ :: _, g, n + 1 => Legs.get g.2 n

/-- A point of each vertex. -/
@[reducible] def Tup : Type → List Type → Type
  | A, [] => A
  | A, B :: Bs => A × Tup B Bs

@[reducible] def Tup.get : {A : Type} → {As : List Type} → Tup A As → (i : Nat) → Vtx A As i
  | _, [], x, _ => x
  | _, _ :: _, x, 0 => x.1
  | _, _ :: _, x, n + 1 => Tup.get x.2 n

/-- The equations a cocone owes: an edge, then the leg at its target, is the leg at its source. -/
@[reducible] def CoconeP {Y : Type} (D : Dia) (g : Colegs Y D.V D.Vs) : Prop :=
  AllEdges (fun e => Comp e.f (g.get e.t.val) = g.get e.s.val) D.E

/-- The equations a cone owes: the leg at an edge's source, then the edge, is the leg at its target. -/
@[reducible] def ConeP {X : Type} (D : Dia) (g : Legs X D.V D.Vs) : Prop :=
  AllEdges (fun e => Comp (g.get e.s.val) e.f = g.get e.t.val) D.E

inductive ColimRel (D : Dia) : (Σ i : Ix D.Vs, Vtx D.V D.Vs i.val) → (Σ i : Ix D.Vs, Vtx D.V D.Vs i.val) → Prop
  | edge (e : Edge D.V D.Vs) (he : e ∈ D.E) (x : Vtx D.V D.Vs e.s.val) : ColimRel D ⟨e.s, x⟩ ⟨e.t, e.f x⟩

/-- The colimit: the points of the vertices, an edge gluing a point to its image. -/
def Colim (D : Dia) : Type := Quot (ColimRel D)

def Coleg (D : Dia) (i : Ix D.Vs) : Vtx D.V D.Vs i.val → Colim D := fun x => Quot.mk _ ⟨i, x⟩

/-- The mediating arrow of a cocone, given the proof of what it owes. -/
def CoMed {Y : Type} (D : Dia) (g : Colegs Y D.V D.Vs) (h : CoconeP D g) : Colim D → Y :=
  Quot.lift (fun p => g.get p.1.val p.2) (by
    intro a b r
    cases r with
    | edge e he x => exact (congrFun (AllEdges.of_mem h he) x).symm)

/-- The legs of a cocone in the context `C`: from the pair of the context and each vertex. -/
@[reducible] def ColegsC (C Y : Type) : Type → List Type → Type
  | A, [] => C × A → Y
  | A, B :: Bs => (C × A → Y) × ColegsC C Y B Bs

@[reducible] def ColegsC.get {C Y : Type} : {A : Type} → {As : List Type} → ColegsC C Y A As → (i : Nat) → C × Vtx A As i → Y
  | _, [], g, _ => g
  | _, _ :: _, g, 0 => g.1
  | _, _ :: _, g, n + 1 => ColegsC.get g.2 n

/-- The legs at a point of the context: a cocone's legs. -/
@[reducible] def ColegsC.at {C Y : Type} : {A : Type} → {As : List Type} → ColegsC C Y A As → C → Colegs Y A As
  | _, [], g, c => fun x => g (c, x)
  | _, _ :: _, g, c => (fun x => g.1 (c, x), ColegsC.at g.2 c)

theorem ColegsC.at_get {C Y : Type} : ∀ {A : Type} {As : List Type} (g : ColegsC C Y A As) (c : C) (i : Nat)
    (x : Vtx A As i), (g.at c).get i x = g.get i (c, x)
  | _, [], _, _, _, _ => rfl
  | _, _ :: _, _, _, 0, _ => rfl
  | _, _ :: _, g, c, n + 1, x => ColegsC.at_get g.2 c n x

/-- The equations a cocone in a context owes: at each point of the context, a cocone. -/
@[reducible] def CoconeCP {C Y : Type} (D : Dia) (g : ColegsC C Y D.V D.Vs) : Prop := ∀ c, CoconeP D (g.at c)

/-- The mediating arrow of a cocone in a context: from the pair of the context and the colimit, at
each point of the context the mediating arrow of the cocone there. -/
def CoMedC {C Y : Type} (D : Dia) (g : ColegsC C Y D.V D.Vs) (h : CoconeCP D g) : C × Colim D → Y :=
  fun p => CoMed D (g.at p.1) (h p.1) p.2

/-- The limit: a point of each vertex, each edge taking its source's to its target's. -/
def Lim (D : Dia) : Type := { x : Tup D.V D.Vs // AllEdges (fun e => e.f (x.get e.s.val) = x.get e.t.val) D.E }

def Leg (D : Dia) (i : Nat) : Lim D → Vtx D.V D.Vs i := fun x => x.1.get i

/-- The tuple of a cone's legs at a point. -/
@[reducible] def Legs.tup {X : Type} : {A : Type} → {As : List Type} → Legs X A As → X → Tup A As
  | _, [], g, x => g x
  | _, _ :: _, g, x => (g.1 x, Legs.tup g.2 x)

theorem Legs.tup_get {X : Type} : ∀ {A : Type} {As : List Type} (g : Legs X A As) (x : X) (i : Nat),
    (g.tup x).get i = g.get i x
  | _, [], _, _, _ => rfl
  | _, _ :: _, _, _, 0 => rfl
  | _, _ :: _, g, x, n + 1 => Legs.tup_get g.2 x n

/-- The mediating arrow of a cone, given the proof of what it owes. -/
def Med {X : Type} (D : Dia) (g : Legs X D.V D.Vs) (h : ConeP D g) : X → Lim D :=
  fun x => ⟨g.tup x, by
    have key : ∀ {es : List (Edge D.V D.Vs)}, AllEdges (fun e => Comp (g.get e.s.val) e.f = g.get e.t.val) es →
        AllEdges (fun e => e.f ((g.tup x).get e.s.val) = (g.tup x).get e.t.val) es := by
      intro es
      induction es with
      | nil => intro _; trivial
      | cons e es ih =>
        intro ⟨he, hs⟩
        refine ⟨?_, ih hs⟩
        show e.f ((g.tup x).get e.s.val) = (g.tup x).get e.t.val
        rw [Legs.tup_get, Legs.tup_get]
        exact congrFun he x
    exact key h⟩

/-! ## The split of an arrow into a variant of two, into the variant of its parts -/

/-- The part of `f` at the injection `k`: the pullback of `f` along `k`, its vertices the
variant, the source and the alternative, in that order (the prover's labels `o`, `x`, `y`). -/
abbrev Part {A O Y : Type} (f : A → O) (k : Y → O) : Dia := Dia.mk O [A, Y] [Edge.mk 1 0 f, Edge.mk 2 0 k]

/-- A test into the Booleans: each point to the part of its value, false first. -/
def SplitBool {A : Type} (f : A → Bool) : A → Lim (Part f Fls) ⊕ Lim (Part f Tru) :=
  fun a => match h : f a with
    | false => Sum.inl ⟨(false, (a, ())), ⟨h, rfl, trivial⟩⟩
    | true => Sum.inr ⟨(true, (a, ())), ⟨h, rfl, trivial⟩⟩

/-- An arrow into a sum of two: each point to the part of its value's alternative. -/
def SplitSum {A Y0 Y1 : Type} (f : A → Y0 ⊕ Y1) : A → Lim (Part f (Inl Y0 Y1)) ⊕ Lim (Part f (Inr Y0 Y1)) :=
  fun a => match h : f a with
    | .inl y => Sum.inl ⟨(f a, (a, y)), ⟨rfl, h.symm, trivial⟩⟩
    | .inr y => Sum.inr ⟨(f a, (a, y)), ⟨rfl, h.symm, trivial⟩⟩

/-! ## Covers: arrows into an object that reach every point -/

@[reducible] def Hits {S : Type} (s : S) : List (Σ G : Type, G → S) → Prop
  | [] => False
  | k :: ks => (∃ x, k.2 x = s) ∨ Hits s ks

/-- The arrows reach every point of `S`: jointly epic. -/
def Covers {S : Type} (ks : List (Σ G : Type, G → S)) : Prop := ∀ s, Hits s ks

/-- Two arrows agree after each of the arrows, at the identity of its source. -/
@[reducible] def AgreeAfter {S C : Type} (l r : S → C) : List (Σ G : Type, G → S) → Prop
  | [] => True
  | k :: ks => App l (App k.2 (Idn k.1)) = App r (App k.2 (Idn k.1)) ∧ AgreeAfter l r ks

theorem Covers.ext {S C : Type} {ks : List (Σ G : Type, G → S)} (hc : Covers ks) {l r : S → C}
    (ha : AgreeAfter l r ks) : l = r := by
  funext s
  have go : ∀ (ks : List (Σ G : Type, G → S)), AgreeAfter l r ks → Hits s ks → l s = r s := by
    intro ks
    induction ks with
    | nil => intro _ h; exact h.elim
    | cons k ks ih =>
      intro ⟨hk, hs⟩ h
      rcases h with ⟨x, rfl⟩ | h
      · exact congrFun hk x
      · exact ih hs h
  exact go ks ha (hc s)

end Lawvere.Cert
