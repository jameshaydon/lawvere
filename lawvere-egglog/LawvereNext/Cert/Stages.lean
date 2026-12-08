import LawvereNext.Cert.Meaning

/-!
# Arrows at a stage

The prover's terms `At f e`, `AtR f e` and `Wk p f` are arrows in the context of a stage `G`, the
source of the head `e` or of `p`: read as functions from `G` beside the source, as in a context.
A term built from one is at that stage too; a head is always an arrow of the base, and so is a
term applied to a head (`App`, `Pre`). An arrow of the base at a stage does not read it (`Lift`).
An equation between an arrow at a stage and one of the base holds after the base one is lifted;
two arrows of the base are never equal because they are equal at a stage, which may be empty.
-/

set_option autoImplicit false

namespace Lawvere.Cert

/-- A base arrow at a stage: it does not read the stage. -/
abbrev Lift {G A B : Type} (f : A → B) : G × A → B := fun p => f p.2
/-- `f`, whose first argument is the context, at the head `e` out of the stage. -/
abbrev AtS {G E X Y : Type} (f : E × X → Y) (e : G → E) : G × X → Y := fun p => f (e p.1, p.2)
abbrev AtSS {G E X Y : Type} (f : G × (E × X) → Y) (e : G → E) : G × X → Y := fun p => f (p.1, (e p.1, p.2))
abbrev AtRS {G E X Y : Type} (f : X × E → Y) (e : G → E) : G × X → Y := fun p => f (p.2, e p.1)
abbrev AtRSS {G E X Y : Type} (f : G × (X × E) → Y) (e : G → E) : G × X → Y := fun p => f (p.1, (p.2, e p.1))
/-- An arrow at the stage `G`, seen at the source of `p : G' → G`. -/
abbrev WkS {G' G X Y : Type} (p : G' → G) (f : G × X → Y) : G' × X → Y := fun q => f (p q.1, q.2)
abbrev WkB {G' G X Y : Type} (p : G' → G) (f : X → Y) : G' × X → Y := fun q => let _ := p; f q.2
/-- An arrow at the stage `G` at the point `g` of it: an arrow of the base. -/
abbrev Pt {G X Y : Type} (f : G × X → Y) (g : G) : X → Y := fun x => f (g, x)
/-- An arrow at a stage after a head out of that stage: an arrow of the base. -/
abbrev AppS {G A B : Type} (f : G × A → B) (v : G → A) : G → B := fun g => f (g, v g)
abbrev CompS {G A B C : Type} (f : G × A → B) (g : G × B → C) : G × A → C := fun p => g (p.1, f p)
abbrev CaseBCS {G E R : Type} (f g : G × (E × Unit) → R) : G × (E × Bool) → R :=
  fun p => cond p.2.2 (f (p.1, (p.2.1, ()))) (g (p.1, (p.2.1, ())))
abbrev CaseCS {G E A B R : Type} (f : G × (E × A) → R) (g : G × (E × B) → R) : G × (E × (A ⊕ B)) → R :=
  fun p => Sum.elim (fun a => f (p.1, (p.2.1, a))) (fun b => g (p.1, (p.2.1, b))) p.2.2

end Lawvere.Cert
