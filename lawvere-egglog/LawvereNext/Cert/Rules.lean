import LawvereNext.Cert.Meaning

/-!
# A lemma for each rule of the prelude

Each lemma is the rule, read in the Lean meaning, proved once. Its parameters are the rule's
variables under their names, so that a step of a derivation is the lemma at the step's
substitution: an object variable is a type, an arrow variable a function whose type Lean finds.
A premise that is an equation, or a fact that carries a proof (a cover), is the hypothesis `hI`
for the premise at position I; a typing, purity or demand premise (`Ty`, `Pure`, `Goal`, `Ask`,
`Var`, `NeedCov`, `Sub`) has none: Lean types the variables itself. A rewrite matches the term
`m0`. The conclusion is the rule's union, in its order.

Not here: the rules of arrows at a stage (`At`, `AtR`, `Wk`, `Pre` and the rules that move
them). The translator checks a step by one of them by unfolding their Lean meanings.
-/

set_option autoImplicit false
set_option linter.unusedSimpArgs false

namespace Lawvere.Cert.R

open Lawvere.Cert

/-! ## Composites from a head -/

theorem ev {α β γ : Type} (f : β → γ) (v : α → β) (m0 : α → γ) (h0 : m0 = App f v) : m0 = App f v := h0
theorem id {α : Type} (a : Type) (v : α → a) (m0 : α → a) (h0 : m0 = App (Idn a) v) : m0 = v := h0
theorem comp {α β γ δ : Type} (f : β → γ) (g : γ → δ) (v : α → β) (m0 : α → δ) (h0 : m0 = App (Comp f g) v) :
    m0 = App g (App f v) := h0
theorem fst {G : Type} (a b : Type) (u : G → a) (v : G → b) (m0 : G → a) (h0 : m0 = App (Fst a b) (Pair u v)) :
    m0 = u := h0
theorem snd {G : Type} (a b : Type) (u : G → a) (v : G → b) (m0 : G → b) (h0 : m0 = App (Snd a b) (Pair u v)) :
    m0 = v := h0
theorem «pair-fusion» {G α β γ : Type} (f : α → β) (g : α → γ) (v : G → α) (m0 : G → β × γ)
    (h0 : m0 = App (Pair f g) v) : m0 = Pair (App f v) (App g v) := h0
theorem «pair-reflection» (a b : Type) (v : a × b → a × b) (h1 : v = Idn (a × b)) : v = Pair (Fst a b) (Snd a b) := h1
theorem «pair-eta» (g a b : Type) (v : g → a × b) : v = Pair (App (Fst a b) v) (App (Snd a b) v) := rfl
theorem unit (g : Type) (u : g → Unit) : u = Bang g := rfl

/-! ## The Booleans -/

theorem caseBC {E R : Type} (gg : Type) (f g : E × Unit → R) (y : gg → E) (b : gg → Bool) (t : gg → R)
    (h0 : t = App (CaseBC f g) (Pair y b)) :
    t = Ite b (App f (Pair y (Bang gg))) (App g (Pair y (Bang gg))) := h0
theorem «ite-true» {G R : Type} (u : G → Unit) (s t : G → R) (m0 : G → R) (h0 : m0 = Ite (App Tru u) s t) :
    m0 = s := h0
theorem «ite-false» {G R : Type} (u : G → Unit) (s t : G → R) (m0 : G → R) (h0 : m0 = Ite (App Fls u) s t) :
    m0 = t := h0
theorem «ite-same» {G R : Type} (b : G → Bool) (s : G → R) (m0 : G → R) (h0 : m0 = Ite b s s) : m0 = s := by
  subst h0; funext x; simp only [Ite, App, Pair, Tru, Fls]; cases b x <;> rfl
theorem «ite-eta» {G : Type} (b : G → Bool) (u v : G → Unit) (m0 : G → Bool) (h0 : m0 = Ite b (App Tru u) (App Fls v)) :
    m0 = b := by
  subst h0; funext x; simp only [Ite, App, Pair, Tru, Fls]; cases b x <;> rfl
theorem «ite-fusion» {G R S : Type} (f : R → S) (b : G → Bool) (s t : G → R) (m0 : G → S)
    (h0 : m0 = App f (Ite b s t)) : m0 = Ite b (App f s) (App f t) := by
  subst h0; funext x; simp only [Ite, App, Pair, Tru, Fls]; cases b x <;> rfl
theorem «ite-pair-l» {G R S : Type} (b : G → Bool) (s t : G → R) (u : G → S) (m0 : G → R × S)
    (h0 : m0 = Pair (Ite b s t) u) : m0 = Ite b (Pair s u) (Pair t u) := by
  subst h0; funext x; simp only [Ite, App, Pair, Tru, Fls]; cases b x <;> rfl
theorem «ite-pair-r» {G R S : Type} (b : G → Bool) (s t : G → R) (u : G → S) (m0 : G → S × R)
    (h0 : m0 = Pair u (Ite b s t)) : m0 = Ite b (Pair u s) (Pair u t) := by
  subst h0; funext x; simp only [Ite, App, Pair, Tru, Fls]; cases b x <;> rfl
theorem «ite-ite» {G R : Type} (b : G → Bool) (c d : G → Bool) (s t : G → R) (m0 : G → R)
    (h0 : m0 = Ite (Ite b c d) s t) : m0 = Ite b (Ite c s t) (Ite d s t) := by
  subst h0; funext x; simp only [Ite, App, Pair, Tru, Fls]; cases b x <;> rfl
theorem «ite-then» {G R : Type} (b : G → Bool) (s t u : G → R) (m0 : G → R) (h0 : m0 = Ite b (Ite b s t) u) :
    m0 = Ite b s u := by
  subst h0; funext x; simp only [Ite, App, Pair, Tru, Fls]; cases b x <;> rfl
theorem «ite-else» {G R : Type} (b : G → Bool) (s t u : G → R) (m0 : G → R) (h0 : m0 = Ite b s (Ite b t u)) :
    m0 = Ite b s u := by
  subst h0; funext x; simp only [Ite, App, Pair, Tru, Fls]; cases b x <;> rfl

/-! ## Variants -/

theorem «caseBool-true» {G R : Type} (f g : Unit → R) (u : G → Unit) (m0 : G → R) (h0 : m0 = App (CaseBool f g) (App Tru u)) :
    m0 = App f u := by subst h0; rfl
theorem «caseBool-false» {G R : Type} (f g : Unit → R) (u : G → Unit) (m0 : G → R) (h0 : m0 = App (CaseBool f g) (App Fls u)) :
    m0 = App g u := by subst h0; rfl
theorem «case-inl» {G R : Type} (a b : Type) (f : a → R) (g : b → R) (v : G → a) (m0 : G → R)
    (h0 : m0 = App (Case f g) (App (Inl a b) v)) : m0 = App f v := h0
theorem «case-inr» {G R : Type} (a b : Type) (f : a → R) (g : b → R) (v : G → b) (m0 : G → R)
    (h0 : m0 = App (Case f g) (App (Inr a b) v)) : m0 = App g v := h0
theorem «caseC-inl» {G E R : Type} (a b : Type) (f : E × a → R) (g : E × b → R) (y : G → E) (v : G → a) (m0 : G → R)
    (h0 : m0 = App (CaseC f g) (Pair y (App (Inl a b) v))) : m0 = App f (Pair y v) := h0
theorem «caseC-inr» {G E R : Type} (a b : Type) (f : E × a → R) (g : E × b → R) (y : G → E) (v : G → b) (m0 : G → R)
    (h0 : m0 = App (CaseC f g) (Pair y (App (Inr a b) v))) : m0 = App g (Pair y v) := h0

/-! ## Exponentials -/

theorem beta {G α : Type} (p b : Type) (f : α × p → b) (h : G → α) (x : G → p) (m0 : G → b)
    (h0 : m0 = App (Apply p b) (Pair (App (Curry f) h) x)) : m0 = App f (Pair h x) := h0

/-! ## Goals: comparison after the identity, the legs, the uncurried form and a cover -/

theorem ext {c : Type} (a : Type) (l r : a → c) (h2 : Ev l (Idn a) = Ev r (Idn a)) : l = r := h2
theorem exp (a p b : Type) (l r : a → p → b)
    (h2 : Comp (Pair (Comp (Fst a p) l) (Snd a p)) (Apply p b) = Comp (Pair (Comp (Fst a p) r) (Snd a p)) (Apply p b)) :
    l = r := by
  funext x y; exact congrFun h2 (x, y)
theorem legs {a : Type} (b c : Type) (l r : a → b × c) (h2 : Comp l (Fst b c) = Comp r (Fst b c))
    (h3 : Comp l (Snd b c) = Comp r (Snd b c)) : l = r := by
  funext x; exact Prod.ext (congrFun h2 x) (congrFun h3 x)
theorem epi {s c gi : Type} (l r : s → c) (i : gi → s) (h2 : Covers [⟨gi, i⟩])
    (h4 : Ev l (App i (Idn gi)) = Ev r (App i (Idn gi))) : l = r :=
  Covers.ext h2 ⟨h4, trivial⟩
theorem case {s c gi gj : Type} (l r : s → c) (i : gi → s) (j : gj → s) (h2 : Covers [⟨gi, i⟩, ⟨gj, j⟩])
    (h5 : Ev l (App i (Idn gi)) = Ev r (App i (Idn gi))) (h6 : Ev l (App j (Idn gj)) = Ev r (App j (Idn gj))) :
    l = r :=
  Covers.ext h2 ⟨h5, h6, trivial⟩
theorem «epi-sub» {s c gi : Type} (l r : s → c) (i : gi → s) (h2 : Covers [⟨gi, i⟩]) (h3 : Comp i l = Comp i r) :
    l = r :=
  Covers.ext h2 ⟨h3, trivial⟩
theorem «case-sub» {s c gi gj : Type} (l r : s → c) (i : gi → s) (j : gj → s) (h2 : Covers [⟨gi, i⟩, ⟨gj, j⟩])
    (h3 : Comp i l = Comp i r) (h4 : Comp j l = Comp j r) : l = r :=
  Covers.ext h2 ⟨h3, h4, trivial⟩

/-! ## Covers -/

theorem «cov-sum» (a b : Type) : Covers [⟨a, Inl a b⟩, ⟨b, Inr a b⟩] := by
  intro s; cases s with
  | inl x => exact .inl ⟨x, rfl⟩
  | inr y => exact .inr (.inl ⟨y, rfl⟩)
theorem «cov-bool» : Covers [⟨Unit, Tru⟩, ⟨Unit, Fls⟩] := by
  intro s; cases s with
  | true => exact .inl ⟨(), rfl⟩
  | false => exact .inr (.inl ⟨(), rfl⟩)

/-- The arrows of a cover of `a`, each beside the identity of `b`: a cover of `a × b`. -/
@[reducible] def leftOf (b : Type) {a : Type} : List (Σ G : Type, G → a) → List (Σ G : Type, G → a × b)
  | [] => []
  | k :: ks => ⟨k.1 × b, Pair (Comp (Fst k.1 b) k.2) (Snd k.1 b)⟩ :: leftOf b ks
@[reducible] def rightOf (a : Type) {b : Type} : List (Σ G : Type, G → b) → List (Σ G : Type, G → a × b)
  | [] => []
  | k :: ks => ⟨a × k.1, Pair (Fst a k.1) (Comp (Snd a k.1) k.2)⟩ :: rightOf a ks

theorem covers_left (b : Type) {a : Type} {ks : List (Σ G : Type, G → a)} (h : Covers ks) : Covers (leftOf b ks) := by
  intro ⟨x, y⟩
  have go : ∀ ks : List (Σ G : Type, G → a), Hits x ks → Hits (x, y) (leftOf b ks) := by
    intro ks; induction ks with
    | nil => intro h; exact h.elim
    | cons k ks ih =>
      intro h; rcases h with ⟨z, hz⟩ | h
      · exact .inl ⟨(z, y), by simp [hz]⟩
      · exact .inr (ih h)
  exact go ks (h x)
theorem covers_right (a : Type) {b : Type} {ks : List (Σ G : Type, G → b)} (h : Covers ks) : Covers (rightOf a ks) := by
  intro ⟨x, y⟩
  have go : ∀ ks : List (Σ G : Type, G → b), Hits y ks → Hits (x, y) (rightOf a ks) := by
    intro ks; induction ks with
    | nil => intro h; exact h.elim
    | cons k ks ih =>
      intro h; rcases h with ⟨z, hz⟩ | h
      · exact .inl ⟨(x, z), by simp [hz]⟩
      · exact .inr (ih h)
  exact go ks (h y)

theorem «cov-sum-left» (a b gi gj : Type) (i : gi → a) (j : gj → a) (h1 : Covers [⟨gi, i⟩, ⟨gj, j⟩]) :
    Covers [⟨gi × b, Pair (Comp (Fst gi b) i) (Snd gi b)⟩, ⟨gj × b, Pair (Comp (Fst gj b) j) (Snd gj b)⟩] :=
  covers_left b h1
theorem «cov-sum-right» (a b gi gj : Type) (i : gi → b) (j : gj → b) (h1 : Covers [⟨gi, i⟩, ⟨gj, j⟩]) :
    Covers [⟨a × gi, Pair (Fst a gi) (Comp (Snd a gi) i)⟩, ⟨a × gj, Pair (Fst a gj) (Comp (Snd a gj) j)⟩] :=
  covers_right a h1
theorem «cov-epi-left» (a b gi : Type) (i : gi → a) (h1 : Covers [⟨gi, i⟩]) :
    Covers [⟨gi × b, Pair (Comp (Fst gi b) i) (Snd gi b)⟩] :=
  covers_left b h1
theorem «cov-epi-right» (a b gi : Type) (i : gi → b) (h1 : Covers [⟨gi, i⟩]) :
    Covers [⟨a × gi, Pair (Fst a gi) (Comp (Snd a gi) i)⟩] :=
  covers_right a h1

/-! ## Generated rules: the same lemmas for every data type and diagram shape -/

/-- Congruence, the equation first so that its type is known when the context is read. -/
theorem congrAt.{u, v} {α : Sort u} {β : Sort v} {a b : α} (h : a = b) (f : α → β) : f a = f b := congrArg f h

/-- A step by a rule that holds by the definitions: the matched term, then the rule's two sides
are equal by unfolding. -/
theorem unfold {α β : Type} {m0 L R : α → β} (h0 : m0 = L) (e : L = R) : m0 = R := h0.trans e

/-- An equation into an exponential, from the equation of the uncurried arrows the prover compares. -/
theorem uncurried {α P B : Type} {l r : α → P → B} (h : Uncurry l = Uncurry r) : l = r :=
  funext fun a => funext fun p => congrFun h (a, p)

/-- A theorem's rule: the theorem after a head. -/
theorem lemma {α β G : Type} {L R : α → β} (thm : L = R) (v : G → α) (m0 : G → β) (h0 : m0 = App L v) :
    m0 = App R v := h0.trans (congrArg (fun k => App k v) thm)

/-- Two actions of a data type over one value agree where their arrows agree at the generic
element of the stage: each arrow at each point of the stage (`fun _ => k` for an arrow of the
base), the premise the arrows seen at the pair of the stage and their source, after its second
projection. Sound at an empty stage too: the conclusion is after a head out of it. -/
theorem «map-arg-ext» {g x y S T : Type} (M : (x → y) → S → T) (K1 K2 : g → x → y) (v : g → S) (t1 t2 : g → T)
    (h0 : t1 = fun a => M (K1 a) (v a)) (h1 : t2 = fun a => M (K2 a) (v a))
    (h3 : (fun q : g × x => K1 q.1 q.2) = (fun q : g × x => K2 q.1 q.2)) : t1 = t2 := by
  subst h0; subst h1; funext a
  have h : K1 a = K2 a := funext fun y => congrFun h3 (a, y)
  rw [h]

/-- The cases of a data type, after a cover by its constructors. -/
theorem cases {s c : Type} (l r : s → c) {ks : List (Σ G : Type, G → s)} (h2 : Covers ks) (hs : AgreeAfter l r ks) :
    l = r :=
  Covers.ext h2 hs

/-- An edge, then the injection at its target, is the injection at its source. -/
theorem «coleg-edge» {G : Type} (D : Dia) (e : Edge D.V D.Vs) (he : e ∈ D.E) (v : G → Vtx D.V D.Vs e.s.val)
    (y : G → Colim D) (h0 : y = App (Coleg D e.t) (App e.f v)) : y = App (Coleg D e.s) v := by
  subst h0; funext x; exact (Quot.sound (ColimRel.edge e he (v x))).symm
theorem «coleg-edge-rev» {G : Type} (D : Dia) (e : Edge D.V D.Vs) (he : e ∈ D.E) (v : G → Vtx D.V D.Vs e.s.val)
    (x : G → Colim D) (h0 : x = App (Coleg D e.s) v) : x = App (Coleg D e.t) (App e.f v) := by
  subst h0; funext x; exact Quot.sound (ColimRel.edge e he (v x))

theorem «comed-coleg» {G Y : Type} (D : Dia) (g : Colegs Y D.V D.Vs) (h : CoconeP D g) (k : Ix D.Vs)
    (v : G → Vtx D.V D.Vs k.val) (t : G → Y) (h0 : t = App (CoMed D g h) (App (Coleg D k) v)) :
    t = App (g.get k.val) v := h0

/-- The same in a context: after the pair of a point of the context and an injection. -/
theorem «comedC-coleg» {G C Y : Type} (D : Dia) (g : ColegsC C Y D.V D.Vs) (h : CoconeCP D g) (k : Ix D.Vs)
    (e : G → C) (v : G → Vtx D.V D.Vs k.val) (t : G → Y) (h0 : t = App (CoMedC D g h) (Pair e (App (Coleg D k) v))) :
    t = App (g.get k.val) (Pair e v) := by
  subst h0; funext x; exact ColegsC.at_get g (e x) k.val (v x)

/-! ## Split -/

/-- The split of the source's point of a point of the part at false is that point, at false. -/
theorem «split-bool-0» {G A : Type} (f : A → Bool) (g : G → Lim (Part f Fls)) (s : G → Lim (Part f Fls) ⊕ Lim (Part f Tru))
    (h0 : s = App (SplitBool f) (App (Leg (Part f Fls) 1) g)) : s = App (Inl _ _) g := by
  subst h0; funext x
  show SplitBool f (g x).1.2.1 = Sum.inl (g x)
  generalize g x = p
  obtain ⟨⟨o, a, u⟩, h1, h2, _⟩ := p
  change f a = o at h1
  change false = o at h2
  subst h2
  unfold SplitBool
  split
  · rfl
  · rename_i h; rw [h] at h1; exact absurd h1 (by decide)

theorem «split-bool-1» {G A : Type} (f : A → Bool) (g : G → Lim (Part f Tru)) (s : G → Lim (Part f Fls) ⊕ Lim (Part f Tru))
    (h0 : s = App (SplitBool f) (App (Leg (Part f Tru) 1) g)) : s = App (Inr _ _) g := by
  subst h0; funext x
  show SplitBool f (g x).1.2.1 = Sum.inr (g x)
  generalize g x = p
  obtain ⟨⟨o, a, u⟩, h1, h2, _⟩ := p
  change f a = o at h1
  change true = o at h2
  subst h2
  unfold SplitBool
  split
  · rename_i h; rw [h] at h1; exact absurd h1 (by decide)
  · rfl

theorem «split-sum-0» {G A Y0 Y1 : Type} (f : A → Y0 ⊕ Y1) (g : G → Lim (Part f (Inl Y0 Y1)))
    (s : G → Lim (Part f (Inl Y0 Y1)) ⊕ Lim (Part f (Inr Y0 Y1)))
    (h0 : s = App (SplitSum f) (App (Leg (Part f (Inl Y0 Y1)) 1) g)) : s = App (Inl _ _) g := by
  subst h0; funext x
  show SplitSum f (g x).1.2.1 = Sum.inl (g x)
  generalize g x = p
  obtain ⟨⟨o, a, y⟩, h1, h2, _⟩ := p
  change f a = o at h1
  change Sum.inl y = o at h2
  subst h2
  unfold SplitSum
  split
  · rename_i y' h
    have e : y' = y := by rw [h] at h1; exact Sum.inl.inj h1
    subst e
    exact congrArg Sum.inl (Subtype.ext (Prod.ext h rfl))
  · rename_i y' h; rw [h] at h1; cases h1

theorem «split-sum-1» {G A Y0 Y1 : Type} (f : A → Y0 ⊕ Y1) (g : G → Lim (Part f (Inr Y0 Y1)))
    (s : G → Lim (Part f (Inl Y0 Y1)) ⊕ Lim (Part f (Inr Y0 Y1)))
    (h0 : s = App (SplitSum f) (App (Leg (Part f (Inr Y0 Y1)) 1) g)) : s = App (Inr _ _) g := by
  subst h0; funext x
  show SplitSum f (g x).1.2.1 = Sum.inr (g x)
  generalize g x = p
  obtain ⟨⟨o, a, y⟩, h1, h2, _⟩ := p
  change f a = o at h1
  change Sum.inr y = o at h2
  subst h2
  unfold SplitSum
  split
  · rename_i y' h; rw [h] at h1; cases h1
  · rename_i y' h
    have e : y' = y := by rw [h] at h1; exact Sum.inr.inj h1
    subst e
    exact congrArg Sum.inr (Subtype.ext (Prod.ext h rfl))

/-- The source's points of the two parts cover the source. -/
theorem «split-bool-cover» {A : Type} (f : A → Bool) :
    Covers [⟨Lim (Part f Fls), Leg (Part f Fls) 1⟩, ⟨Lim (Part f Tru), Leg (Part f Tru) 1⟩] := by
  intro a
  cases h : f a with
  | false => exact .inl ⟨⟨(false, (a, ())), ⟨h, rfl, trivial⟩⟩, rfl⟩
  | true => exact .inr (.inl ⟨⟨(true, (a, ())), ⟨h, rfl, trivial⟩⟩, rfl⟩)

theorem «split-sum-cover» {A Y0 Y1 : Type} (f : A → Y0 ⊕ Y1) :
    Covers [⟨Lim (Part f (Inl Y0 Y1)), Leg (Part f (Inl Y0 Y1)) 1⟩, ⟨Lim (Part f (Inr Y0 Y1)), Leg (Part f (Inr Y0 Y1)) 1⟩] := by
  intro a
  cases h : f a with
  | inl y => exact .inl ⟨⟨(f a, (a, y)), ⟨rfl, h.symm, trivial⟩⟩, rfl⟩
  | inr y => exact .inr (.inl ⟨⟨(f a, (a, y)), ⟨rfl, h.symm, trivial⟩⟩, rfl⟩)

/-- The ends of a diagram's edges, by index. -/
def skeleton (D : Dia) : List (Nat × Nat) := D.E.map fun e => (e.s.val, e.t.val)

/-- Whether the vertex `i` is a sink or has an edge into one, by the skeleton alone: decided
without the diagram's arrows, which may be a statement's variables. -/
def reaches (sk : List (Nat × Nat)) (sinks : List Nat) (i : Nat) : Bool :=
  sinks.contains i || sk.any fun (s, t) => s == i && sinks.contains t

theorem reaches_spec (D : Dia) (sinks : List Nat) (i : Ix D.Vs) (h : reaches (skeleton D) sinks i.val = true) :
    i.val ∈ sinks ∨ ∃ e ∈ D.E, e.s = i ∧ e.t.val ∈ sinks := by
  simp only [reaches, Bool.or_eq_true, List.contains_iff_mem, List.any_eq_true, Bool.and_eq_true, beq_iff_eq,
    skeleton, List.mem_map] at h
  rcases h with h | ⟨_, ⟨e, he, rfl⟩, hs, ht⟩
  · exact .inl h
  · exact .inr ⟨e, he, Fin.ext hs, ht⟩

theorem hits_of_mem {S X : Type} : ∀ (ks : List X) (f : X → Σ G : Type, G → S) (s : S) (k : X), k ∈ ks →
    ∀ y : (f k).1, (f k).2 y = s → Hits s (ks.map f)
  | k' :: ks, f, s, k, hk, y, hy => by
    rcases List.mem_cons.mp hk with rfl | hk
    · exact .inl ⟨y, hy⟩
    · exact .inr (hits_of_mem ks f s k hk y hy)

/-- The injections at the sinks cover the colimit when every other vertex has an edge into one. -/
theorem «colim-cover» (D : Dia) (ks : List (Ix D.Vs)) (n : Nat) (hn : D.Vs.length + 1 = n)
    (sk : List (Nat × Nat)) (hs : skeleton D = sk) (ns : List Nat) (hk : ks.map (·.val) = ns)
    (h : ∀ i, i < n → reaches sk ns i = true) :
    Covers (ks.map fun k => ⟨Vtx D.V D.Vs k.val, Coleg D k⟩) := by
  intro s
  induction s using Quot.ind with
  | mk p =>
    obtain ⟨i, x⟩ := p
    have hit : ∀ k ∈ ks, ∀ y : Vtx D.V D.Vs k.val, Coleg D k y = Quot.mk _ ⟨i, x⟩ →
        Hits (Quot.mk _ ⟨i, x⟩ : Colim D) (ks.map fun k => ⟨Vtx D.V D.Vs k.val, Coleg D k⟩) :=
      fun k hk y hy => hits_of_mem ks (fun k => ⟨Vtx D.V D.Vs k.val, Coleg D k⟩) _ k hk y hy
    subst hs; subst hk
    rcases reaches_spec D _ i (h i.val (hn ▸ i.isLt)) with hm | ⟨e, he, hs, ht⟩
    · obtain ⟨k, hk, hv⟩ := List.mem_map.mp hm
      have : k = i := Fin.ext hv
      subst this
      exact hit k hk x rfl
    · obtain ⟨k, hk, hv⟩ := List.mem_map.mp ht
      have : e.t = k := Fin.ext hv.symm
      subst hs; subst this
      exact hit e.t hk (e.f x) (Quot.sound (ColimRel.edge e he x)).symm

/-- The vertices reached from `roots` along the skeleton's edges in at most `k` steps. -/
def reached (sk : List (Nat × Nat)) (roots : List Nat) : Nat → List Nat
  | 0 => roots
  | k + 1 =>
    let r := reached sk roots k
    r ++ sk.filterMap fun (s, t) => if r.contains s then some t else none

/-- Two points of a limit that agree at the roots agree at every vertex reached from them: an
edge's target is the edge applied at its source. -/
theorem reached_agree (D : Dia) (a b : Lim D) (roots : List Nat) (ha : ∀ r ∈ roots, a.1.get r = b.1.get r) :
    ∀ k, ∀ i ∈ reached (skeleton D) roots k, a.1.get i = b.1.get i
  | 0 => ha
  | k + 1 => by
    intro i hi
    simp only [reached, List.mem_append, List.mem_filterMap] at hi
    rcases hi with hi | ⟨⟨s, t⟩, hm, he⟩
    · exact reached_agree D a b roots ha k i hi
    · by_cases hc : (reached (skeleton D) roots k).contains s = true
      · simp only [hc, ite_true, Option.some.injEq] at he
        subst he
        obtain ⟨e, hE, hst⟩ := List.mem_map.mp hm
        simp only [Prod.mk.injEq] at hst
        obtain ⟨rfl, rfl⟩ := hst
        have ih := reached_agree D a b roots ha k e.s.val (List.contains_iff_mem.mp hc)
        exact (AllEdges.of_mem a.2 hE).symm.trans ((congrArg e.f ih).trans (AllEdges.of_mem b.2 hE))
      · simp only [hc, Bool.false_eq_true, ite_false, reduceCtorEq] at he

theorem Tup.ext_get : ∀ {A : Type} {As : List Type} (x y : Tup A As), (∀ i, i ≤ As.length → x.get i = y.get i) → x = y
  | _, [], _, _, h => h 0 (Nat.zero_le _)
  | _, _ :: _, x, y, h =>
    Prod.ext (h 0 (Nat.zero_le _)) (Tup.ext_get x.2 y.2 fun i hi => h (i + 1) (Nat.succ_le_succ hi))

/-- Two arrows into a limit agree after the leg at each of the vertices. -/
@[reducible] def LegsAgree {G : Type} (D : Dia) (x y : G → Lim D) : List Nat → Prop
  | [] => True
  | r :: rs => App (Leg D r) x = App (Leg D r) y ∧ LegsAgree D x y rs

theorem LegsAgree.get {G : Type} {D : Dia} {x y : G → Lim D} :
    ∀ {rs : List Nat}, LegsAgree D x y rs → ∀ r ∈ rs, ∀ g, (x g).1.get r = (y g).1.get r
  | _ :: _, ⟨h, _⟩, _, .head _, g => congrFun h g
  | _ :: _, ⟨_, hs⟩, r, .tail _ m, g => LegsAgree.get hs r m g

/-- Two arrows into a limit with equal legs at the roots are equal, when every vertex is reached
from the roots along the edges: decided on the skeleton, without the diagram's arrows. The rules
`lim-ext` (two heads) and `legs` (a goal's two sides) both. -/
theorem «lim-ext» {G : Type} (D : Dia) (roots : List Nat) (n : Nat) (hn : D.Vs.length + 1 = n)
    (sk : List (Nat × Nat)) (hs : skeleton D = sk) (h : ∀ i, i < n → (reached sk roots n).contains i = true)
    (x y : G → Lim D) (hl : LegsAgree D x y roots) : x = y := by
  subst hs; subst hn
  funext g
  apply Subtype.ext
  apply Tup.ext_get
  intro i hi
  exact reached_agree D (x g) (y g) roots (fun r hr => hl.get r hr g) _ i
    (List.contains_iff_mem.mp (h i (Nat.lt_succ_of_le hi)))

theorem «med-leg» {G X : Type} (D : Dia) (g : Legs X D.V D.Vs) (h : ConeP D g) (k : Nat) (v : G → X)
    (t : G → Vtx D.V D.Vs k) (h0 : t = App (Leg D k) (App (Med D g h) v)) : t = App (g.get k) v := by
  subst h0; funext x; exact Legs.tup_get g (v x) k

theorem «leg-edge» {G : Type} (D : Dia) (e : Edge D.V D.Vs) (he : e ∈ D.E) (v : G → Lim D)
    (x : G → Vtx D.V D.Vs e.s.val) (h0 : x = App (Leg D e.s.val) v) : App e.f x = App (Leg D e.t.val) v := by
  subst h0; funext y; exact AllEdges.of_mem (v y).2 he

end Lawvere.Cert.R
