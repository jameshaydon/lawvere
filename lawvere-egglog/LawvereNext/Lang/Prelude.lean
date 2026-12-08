/-!
# The prelude of the prover

The egglog theory that every emitted program starts with: arrows with their sources, the laws
of records, variants and the booleans, and the goal-directed principles. It is data: one
string, printed by the command lawvere prelude.
-/

namespace Lawvere.Lang

def prelude : String := r#";;; The prelude: the theory of the language as rewriting of arrows. The same for every
;;; program. Lists and trees are not
;;; built in (a data type's constructors, folds, action and comparison after constructors are
;;; generated with it), the case analyses in a context have the context first, exponentials
;;; are added, there is no uniqueness rule (induction is the driver's, by scopes), and a
;;; statement reports its verdict by a fact.
;;;
;;; One sort of terms: arrows. Every term has a source and a target (Ty).
;;; (App f x) is "x then f": the composite of an arrow x, whose source is known
;;; (the head), with f. A composite is kept left-nested from its head:
;;; ((x f) g) h; associativity is the one-way rule "comp". A statement l == r
;;; between arrows out of S is compared after heads into S: the identity of S
;;; (seen through its legs if S is a record), the injections of a variant, the
;;; constructors of a data type. No head lacks a source; the constants into
;;; the unit are (Bang g), one for each source g.
;;;
;;; (At f e), for a head e : G -> E and f : E * X -> Y, is f with its first
;;; argument at e: an arrow X -> Y in the context of the stage G, composable
;;; only with heads out of G. (Wk p f) is f seen at the source of p : G' -> G.

(sort Ob)
(sort Arr)

(constructor One () Ob)
(constructor Bool () Ob)
(constructor Prod (Ob Ob) Ob)
(constructor Sum (Ob Ob) Ob)
(constructor Exp (Ob Ob) Ob)              ; (Exp p b): arrows from p to b

(constructor Id (Ob) Arr)
(constructor Comp (Arr Arr) Arr)          ; diagrammatic: (Comp f g) is f then g
(constructor Fst (Ob Ob) Arr)
(constructor Snd (Ob Ob) Arr)
(constructor Pair (Arr Arr) Arr)          ; the mediating arrow of a cone of two legs
(constructor Bang (Ob) Arr)
(constructor Tru () Arr)
(constructor Fls () Arr)
(constructor CaseBC (Arr Arr) Arr)        ; [true = f, false = g] in a context: E * Bool -> R, the legs from E * 1
(constructor CaseC (Arr Arr) Arr)         ; [inl = f, inr = g] in a context: E * (A + B) -> R, the legs from E * A, E * B
(constructor Curry (Arr) Arr)             ; (Curry f) : A -> Exp p b for f : A * p -> b
(constructor Apply (Ob Ob) Arr)           ; evaluation : Exp p b * p -> b
(constructor CaseBool (Arr Arr) Arr)      ; [true = f, false = g] : Bool -> R
(constructor Inl (Ob Ob) Arr)
(constructor Inr (Ob Ob) Arr)
(constructor Case (Arr Arr) Arr)          ; [inl = f, inr = g]
(constructor At (Arr Arr) Arr)
(constructor AtR (Arr Arr) Arr)
(constructor Wk (Arr Arr) Arr)
(constructor Pre (Arr Arr) Arr)

(constructor App (Arr Arr) Arr)           ; (App f x) is x then f, x the head
(constructor Ite (Arr Arr Arr) Arr)       ; (Ite b s t) : G -> R for b : G -> Bool, s, t : G -> R:
                                          ; <b, id> @1 [true = .2 s, false = .2 t]
(constructor Ev (Arr Arr) Arr)            ; (App f x) as asked for by a goal; never subsumed

(sort Nat)
(constructor Z () Nat)
(constructor S (Nat) Nat)
(relation Tick (Nat))

(relation Ty (Arr Ob Ob))
(relation Ask (Arr Arr))                  ; a statement to prove, as asked
(relation Pure (Arr))
(relation Goal (Arr Arr))                 ; a statement to prove between arrows of the base: demand, never a fact
(relation Var (Arr))                      ; a head made of legs of an identity: expanded through its legs
(relation NeedCov (Ob))
(relation UCov (Ob Arr))                  ; an epic arrow into the object
(relation Sub (Ob Arr))
(relation SCov (Ob Arr Arr))              ; two arrows into the object that are jointly epic

(ruleset typing)
(ruleset ev)
(ruleset fixp)
(ruleset simp)
(ruleset goal)
(ruleset lemmas)
(ruleset tick)
(ruleset verdict)
(relation Stmt (Arr Arr))                 ; the statement of the run
(relation Proved ())
(rule ((Stmt l r) (= l r)) ((Proved)) :ruleset verdict :name "verdict")

(rule ((Tick n)) ((Tick (S n))) :ruleset tick :name "tick")

;; ---- typing ----------------------------------------------------------------
(rule ((= f (Id a))) ((Ty f a a)) :ruleset typing)
(rule ((= f (Comp g h)) (Ty g a b) (Ty h b c)) ((Ty f a c)) :ruleset typing)
(rule ((= f (Fst a b))) ((Ty f (Prod a b) a)) :ruleset typing)
(rule ((= f (Snd a b))) ((Ty f (Prod a b) b)) :ruleset typing)
(rule ((= f (Pair g h)) (Ty g a b) (Ty h a c)) ((Ty f a (Prod b c))) :ruleset typing)
(rule ((= f (Bang a))) ((Ty f a (One))) :ruleset typing)
(rule ((= f (Tru))) ((Ty f (One) (Bool))) :ruleset typing)
(rule ((= f (Fls))) ((Ty f (One) (Bool))) :ruleset typing)
(rule ((= f (CaseBC g h)) (Ty g (Prod e (One)) r) (Ty h (Prod e (One)) r))
      ((Ty f (Prod e (Bool)) r)) :ruleset typing)
(rule ((= f (CaseC g h)) (Ty g (Prod e a) r) (Ty h (Prod e b) r)) ((Ty f (Prod e (Sum a b)) r)) :ruleset typing)
(rule ((= f (Curry g)) (Ty g (Prod a p) b)) ((Ty f a (Exp p b))) :ruleset typing)
(rule ((= f (Apply p b))) ((Ty f (Prod (Exp p b) p) b)) :ruleset typing)
(rule ((= f (CaseBool g h)) (Ty g (One) r) (Ty h (One) r)) ((Ty f (Bool) r)) :ruleset typing)
(rule ((= f (Inl a b))) ((Ty f a (Sum a b))) :ruleset typing)
(rule ((= f (Inr a b))) ((Ty f b (Sum a b))) :ruleset typing)
(rule ((= f (Case g h)) (Ty g a r) (Ty h b r)) ((Ty f (Sum a b) r)) :ruleset typing)
(rule ((= f (At g v)) (Ty g (Prod e x) y)) ((Ty f x y)) :ruleset typing)
(rule ((= f (AtR g v)) (Ty g (Prod x e) y)) ((Ty f x y)) :ruleset typing)
(rule ((= f (Wk p g)) (Ty g x y)) ((Ty f x y)) :ruleset typing)
(rule ((= t (App f x)) (Ty f a c) (Ty x g a2)) ((Ty t g c)) :ruleset typing)
(rule ((= t (Pre p x)) (Ty p g2 g) (Ty x g3 a)) ((Ty t g2 a)) :ruleset typing)
(rule ((= t (Ev f x)) (Ty f a c) (Ty x g a2)) ((Ty t g c)) :ruleset typing)
(rule ((= t (Ite b s u)) (Ty s g c)) ((Ty t g c)) :ruleset typing)
;; the unit: the arrow into it from a source is unique. One way, onto the name
;; that carries the source, so that it terminates.
(rule ((Ty u g (One))) ((union u (Bang g))) :ruleset typing :name "unit")

;; ---- arrows of the base, and goals ------------------------------------------------
;; (Pure f): f is built without At: an arrow of the base category, the same at every
;; stage. A statement asked for (Ask) is a goal only between such arrows: the principles
;; below compare the two sides after arrows of the base into their source.
(rule ((= f (Id a0))) ((Pure f)) :ruleset typing)
(rule ((= f (Fst a0 a1))) ((Pure f)) :ruleset typing)
(rule ((= f (Snd a0 a1))) ((Pure f)) :ruleset typing)
(rule ((= f (Bang a0))) ((Pure f)) :ruleset typing)
(rule ((= f (Tru))) ((Pure f)) :ruleset typing)
(rule ((= f (Fls))) ((Pure f)) :ruleset typing)
(rule ((= f (Inl a0 a1))) ((Pure f)) :ruleset typing)
(rule ((= f (Inr a0 a1))) ((Pure f)) :ruleset typing)
(rule ((= f (Comp g0 g1)) (Pure g0) (Pure g1)) ((Pure f)) :ruleset typing)
(rule ((= f (Pair g0 g1)) (Pure g0) (Pure g1)) ((Pure f)) :ruleset typing)
(rule ((= f (CaseBC g0 g1)) (Pure g0) (Pure g1)) ((Pure f)) :ruleset typing)
(rule ((= f (CaseC g0 g1)) (Pure g0) (Pure g1)) ((Pure f)) :ruleset typing)
(rule ((= f (Curry g0)) (Pure g0)) ((Pure f)) :ruleset typing)
(rule ((= f (Apply a0 a1))) ((Pure f)) :ruleset typing)
(rule ((= f (CaseBool g0 g1)) (Pure g0) (Pure g1)) ((Pure f)) :ruleset typing)
(rule ((= f (Case g0 g1)) (Pure g0) (Pure g1)) ((Pure f)) :ruleset typing)
(rule ((= t (App f x)) (Pure f) (Pure x)) ((Pure t)) :ruleset typing :name "pure-app")
(rule ((Ask l r) (Pure l) (Pure r)) ((Goal l r)) :ruleset typing :name "ask")

;; ---- a composite from its head: identity, associativity, cones -----------------
(rewrite (Ev f v) (App f v) :ruleset ev :name "ev")
(rewrite (App (Id a) v) v :ruleset ev :name "id")
(rewrite (App (Comp f g) v) (App g (App f v)) :ruleset ev :name "comp")
(rewrite (App (Fst a b) (Pair u v)) u :ruleset ev :name "fst")
(rewrite (App (Snd a b) (Pair u v)) v :ruleset ev :name "snd")
(rewrite (App (Pair f g) v) (Pair (App f v) (App g v)) :ruleset ev :name "pair-fusion")
;; reflection: an identity, or a leg of one, into a record is the cone of its legs
(rule ((Var v) (= v (Id (Prod a b))))
      ((union v (Pair (Fst a b) (Snd a b))) (Var (Fst a b)) (Var (Snd a b)))
      :ruleset ev :name "pair-reflection")
(rule ((Var v) (Ty v g (Prod a b)))
      ((union v (Pair (App (Fst a b) v) (App (Snd a b) v))) (Var (App (Fst a b) v)) (Var (App (Snd a b) v)))
      :ruleset ev :name "pair-eta")
;; an arrow in the context of a stage, after a head out of that stage
(rule ((= t (App (At f e) v)) (Ty e g a) (Ty v g b)) ((union t (App f (Pair e v)))) :ruleset ev :name "at")
(rule ((= t (App (AtR f e) v)) (Ty e g a) (Ty v g b)) ((union t (App f (Pair v e)))) :ruleset ev :name "atR")
;; (Wk p f): an arrow in the context of a stage, seen at the source of p, an arrow
;; into that stage. (Pre p x) is p then x, for a head x out of that stage: it is
;; pushed to the legs of the identity of the stage, where it is p then the leg.
;; Only where p goes into the stage of e: the types do not record a stage, so the rule asks it.
(rule ((= w (Wk p (At f e))) (Ty p g2 g) (Ty e g a)) ((union w (At (Wk p f) (Pre p e)))) :ruleset ev :name "wk-at")
(rule ((= w (Wk p (AtR f e))) (Ty p g2 g) (Ty e g a)) ((union w (AtR (Wk p f) (Pre p e)))) :ruleset ev :name "wk-atR")
(rule ((= t (Pre p x)) (Var x) (= x (Id g))) ((union t p) (subsume (Pre p x))) :ruleset simp :name "pre-id")
(rule ((= t (Pre p x)) (Var x) (= x (Fst a b))) ((union t (App (Fst a b) p)) (subsume (Pre p x))) :ruleset simp :name "pre-fst")
(rule ((= t (Pre p x)) (Var x) (= x (Snd a b))) ((union t (App (Snd a b) p)) (subsume (Pre p x))) :ruleset simp :name "pre-snd")
(rule ((= t (Pre p x)) (Var x) (= x (App f y)) (Var y) (Pure f)) ((union t (App f (Pre p y))) (subsume (Pre p x))) :ruleset simp :name "pre-leg")
(rule ((= t (Pre p x)) (= x (App f y))) ((union t (App (Wk p f) (Pre p y))) (subsume (Pre p x))) :ruleset ev :name "pre-assoc")
(rule ((= t (Pre p x)) (= x (Pair u v))) ((union t (Pair (Pre p u) (Pre p v))) (subsume (Pre p x))) :ruleset ev :name "pre-pair")
(rule ((= t (Pre p x)) (= x (Ite b u v))) ((union t (Ite (Pre p b) (Pre p u) (Pre p v))) (subsume (Pre p x))) :ruleset ev :name "pre-ite")
(rewrite (Wk p (Comp f g)) (Comp (Wk p f) (Wk p g)) :ruleset ev :name "wk-comp")
(rewrite (Wk p (Pair f g)) (Pair (Wk p f) (Wk p g)) :ruleset ev :name "wk-pair")
(rewrite (Wk p (Case f g)) (Case (Wk p f) (Wk p g)) :ruleset ev :name "wk-case")
(rewrite (Wk p (CaseBC f g)) (CaseBC (Wk p f) (Wk p g)) :ruleset ev :name "wk-caseBC")
(rewrite (Wk p (CaseC f g)) (CaseC (Wk p f) (Wk p g)) :ruleset ev :name "wk-caseC")
(rewrite (Wk p (Curry f)) (Curry (Wk p f)) :ruleset ev :name "wk-curry")
(rewrite (Wk p (Apply a b)) (Apply a b) :ruleset ev :name "wk-apply")
(rewrite (Wk p (CaseBool f g)) (CaseBool (Wk p f) (Wk p g)) :ruleset ev :name "wk-caseBool")
(rewrite (Wk p (Id a)) (Id a) :ruleset ev :name "wk-id")
(rewrite (Wk p (Fst a b)) (Fst a b) :ruleset ev :name "wk-fst")
(rewrite (Wk p (Snd a b)) (Snd a b) :ruleset ev :name "wk-snd")
(rewrite (Wk p (Bang a)) (Bang a) :ruleset ev :name "wk-bang")
(rewrite (Wk p (Tru)) (Tru) :ruleset ev :name "wk-tru")
(rewrite (Wk p (Fls)) (Fls) :ruleset ev :name "wk-fls")
(rewrite (Wk p (Inl a b)) (Inl a b) :ruleset ev :name "wk-inl")
(rewrite (Wk p (Inr a b)) (Inr a b) :ruleset ev :name "wk-inr")
;; An application that returns its head is not matched again.
(rule ((= c (App f c))) ((subsume (App f c))) :ruleset fixp :name "fixed-point")

;; ---- booleans: the cocone on the two parts of a stage --------------------------
(rule ((= t (App (CaseBC f g) (Pair y b))) (Ty b gg (Bool)))
      ((union t (Ite b (App f (Pair y (Bang gg))) (App g (Pair y (Bang gg)))))) :ruleset ev :name "caseBC")
(rewrite (Ite (App (Tru) u) s t) s :subsume :ruleset simp :name "ite-true")
(rewrite (Ite (App (Fls) u) s t) t :subsume :ruleset simp :name "ite-false")
(rewrite (Ite b s s) s :subsume :ruleset simp :name "ite-same")
(rewrite (Ite b (App (Tru) u) (App (Fls) v)) b :subsume :ruleset simp :name "ite-eta")
;; A leg of an identity that is found equal to a cocone on the parts of its stage is not
;; split wherever it occurs: the cocone is not matched again.
(rule ((Var v) (= v (Ite b s t))) ((subsume (Ite b s t))) :ruleset simp :name "ite-var")
;; Two tests each a cocone on the other's parts with the same branches (x = Ite y s t and
;; y = Ite x s t, as a lemma that xor twice is the identity makes them): distributing a test
;; through the other grows both branches at each turn without end. Neither is matched again (by
;; symmetry, both match); in simp, so that a test already known still selects its branch.
(rule ((= x (Ite y s t)) (= y (Ite x s t))) ((subsume (Ite y s t))) :ruleset simp :name "ite-test-cycle")
(rewrite (App f (Ite b s t)) (Ite b (App f s) (App f t)) :ruleset ev :name "ite-fusion")
(rewrite (Pair (Ite b s t) u) (Ite b (Pair s u) (Pair t u)) :ruleset ev :name "ite-pair-l")
(rewrite (Pair u (Ite b s t)) (Ite b (Pair u s) (Pair u t)) :ruleset ev :name "ite-pair-r")
(rewrite (Ite (Ite b c d) s t) (Ite b (Ite c s t) (Ite d s t)) :ruleset ev :name "ite-ite")
(rewrite (Ite b (Ite b s t) u) (Ite b s u) :subsume :ruleset simp :name "ite-then")
(rewrite (Ite b s (Ite b t u)) (Ite b s u) :subsume :ruleset simp :name "ite-else")

;; ---- sums: an injection followed by the mediating arrow -------------------------
(rewrite (App (CaseBool f g) (App (Tru) u)) (App f u) :ruleset ev :name "caseBool-true")
(rewrite (App (CaseBool f g) (App (Fls) u)) (App g u) :ruleset ev :name "caseBool-false")
(rewrite (App (Case f g) (App (Inl a b) v)) (App f v) :ruleset ev :name "case-inl")
(rewrite (App (Case f g) (App (Inr a b) v)) (App g v) :ruleset ev :name "case-inr")
(rewrite (App (CaseC f g) (Pair y (App (Inl a b) v))) (App f (Pair y v)) :ruleset ev :name "caseC-inl")
(rewrite (App (CaseC f g) (Pair y (App (Inr a b) v))) (App g (Pair y v)) :ruleset ev :name "caseC-inr")

;; ---- exponentials: computation at a head, and an evaluation at a curried arrow at a stage -----
(rewrite (App (Apply p b) (Pair (App (Curry f) h) x)) (App f (Pair h x)) :ruleset ev :name "beta")
(rule ((= t (At (Apply p b) (App (Curry f) e)))) ((union t (At f e)) (subsume (At (Apply p b) (App (Curry f) e))))
      :ruleset ev :name "at-beta")
;; an arrow of a context that does not read it, at a stage, is the base arrow: the At node is
;; not kept (as a free union it would stay in the base arrow's class and wk-at would loop on it)
(rule ((= t (At (Comp (Snd a b) c) e))) ((union t c) (subsume (At (Comp (Snd a b) c) e))) :ruleset ev :name "at-closed")
(rule ((= t (At (Snd a b) e))) ((union t (Id b)) (subsume (At (Snd a b) e))) :ruleset ev :name "at-closed-id")


;; ---- goal-directed principles: each fires only on a Goal ------------------------
;; The arrows into the source of a goal after which its two sides are compared:
;; the identity; for a variant its injections; for a data type its constructors
;; (generated with the data type); for a record, those of one component beside the legs to the others
;; (distribution of a record over a variant). Each is followed from the identity
;; of its own source.
(rule ((Goal l r) (Ty l a c)) ((NeedCov a)) :ruleset typing :name "goal-source")
(rule ((NeedCov (Prod a b))) ((NeedCov a) (NeedCov b)) :ruleset typing :name "cov-prod")
(rule ((NeedCov (Sum a b))) ((SCov (Sum a b) (Inl a b) (Inr a b))) :ruleset typing :name "cov-sum")
(rule ((NeedCov (Bool))) ((SCov (Bool) (Tru) (Fls))) :ruleset typing :name "cov-bool")
(rule ((NeedCov (Prod a b)) (SCov a i j) (Ty i gi a) (Ty j gj a))
      ((SCov (Prod a b) (Pair (Comp (Fst gi b) i) (Snd gi b)) (Pair (Comp (Fst gj b) j) (Snd gj b))))
      :ruleset typing :name "cov-sum-left")
(rule ((NeedCov (Prod a b)) (SCov b i j) (Ty i gi b) (Ty j gj b))
      ((SCov (Prod a b) (Pair (Fst a gi) (Comp (Snd a gi) i)) (Pair (Fst a gj) (Comp (Snd a gj) j))))
      :ruleset typing :name "cov-sum-right")

;; (Sub s i): the goal after i is also taken as a goal of its own, i l == i r, with the
;; heads into its source. For the colegs of a colimit: not for the constructors of a data
;; type, where it would unfold without end.
(rule ((NeedCov (Prod a b)) (Sub a i) (Ty i gi a))
      ((Sub (Prod a b) (Pair (Comp (Fst gi b) i) (Snd gi b)))) :ruleset typing :name "cov-sub-left")
(rule ((NeedCov (Prod a b)) (Sub b i) (Ty i gi b))
      ((Sub (Prod a b) (Pair (Fst a gi) (Comp (Snd a gi) i)))) :ruleset typing :name "cov-sub-right")
(rule ((NeedCov (Prod a b)) (UCov a i) (Ty i gi a))
      ((UCov (Prod a b) (Pair (Comp (Fst gi b) i) (Snd gi b)))) :ruleset typing :name "cov-epi-left")
(rule ((NeedCov (Prod a b)) (UCov b i) (Ty i gi b))
      ((UCov (Prod a b) (Pair (Fst a gi) (Comp (Snd a gi) i)))) :ruleset typing :name "cov-epi-right")

;; identity: l == r if id l == id r.
(rule ((Goal l r) (Ty l a c)) ((Ev l (Id a)) (Ev r (Id a)) (Var (Id a))) :ruleset goal :name "ext-demand")
(rule ((Goal l r) (Ty l a c) (= (Ev l (Id a)) (Ev r (Id a)))) ((union l r)) :ruleset goal :name "ext")
;; a goal into an exponential is compared uncurried: l == r if (l * id) ev == (r * id) ev.
(rule ((Goal l r) (Ty l a (Exp p b)))
      ((Ask (Comp (Pair (Comp (Fst a p) l) (Snd a p)) (Apply p b)) (Comp (Pair (Comp (Fst a p) r) (Snd a p)) (Apply p b))))
      :ruleset goal :name "exp-demand")
(rule ((Goal l r) (Ty l a (Exp p b))
       (= (Comp (Pair (Comp (Fst a p) l) (Snd a p)) (Apply p b)) (Comp (Pair (Comp (Fst a p) r) (Snd a p)) (Apply p b))))
      ((union l r)) :ruleset goal :name "exp")
;; a goal between arrows into a record: l == r if l .1 == r .1 and l .2 == r .2, each asked
;; as a statement of its own.
(rule ((Goal l r) (Ty l a (Prod b c)))
      ((Ask (Comp l (Fst b c)) (Comp r (Fst b c))) (Ask (Comp l (Snd b c)) (Comp r (Snd b c))))
      :ruleset goal :name "legs-demand")
(rule ((Goal l r) (Ty l a (Prod b c))
       (= (Comp l (Fst b c)) (Comp r (Fst b c))) (= (Comp l (Snd b c)) (Comp r (Snd b c))))
      ((union l r)) :ruleset goal :name "legs")
;; reflection backwards: l == r if i l == i r, for i epic; if also j l == j r, for i and j jointly epic.
(rule ((Goal l r) (Ty l s c) (UCov s i) (Ty i gi s))
      ((Ev l (App i (Id gi))) (Ev r (App i (Id gi))) (Var (Id gi))) :ruleset goal :name "epi-demand")
(rule ((Goal l r) (Ty l s c) (UCov s i) (Ty i gi s) (= (Ev l (App i (Id gi))) (Ev r (App i (Id gi)))))
      ((union l r)) :ruleset goal :name "epi")
(rule ((Goal l r) (Ty l s c) (SCov s i j) (Ty i gi s) (Ty j gj s))
      ((Ev l (App i (Id gi))) (Ev r (App i (Id gi))) (Ev l (App j (Id gj))) (Ev r (App j (Id gj)))
       (Var (Id gi)) (Var (Id gj)))
      :ruleset goal :name "case-demand")
(rule ((Goal l r) (Ty l s c) (SCov s i j) (Ty i gi s) (Ty j gj s)
       (= (Ev l (App i (Id gi))) (Ev r (App i (Id gi)))) (= (Ev l (App j (Id gj))) (Ev r (App j (Id gj)))))
      ((union l r)) :ruleset goal :name "case")
(rule ((Goal l r) (Ty l s c) (Sub s i)) ((Goal (Comp i l) (Comp i r))) :ruleset goal :name "sub-goal")
(rule ((Goal l r) (Ty l s c) (UCov s i) (= (Comp i l) (Comp i r))) ((union l r)) :ruleset goal :name "epi-sub")
(rule ((Goal l r) (Ty l s c) (SCov s i j) (= (Comp i l) (Comp i r)) (= (Comp j l) (Comp j r)))
      ((union l r)) :ruleset goal :name "case-sub")

;; ---- limits and colimits of diagrams with edges ----------------------------------
;; A diagram is a term of the sort Dia, one constructor for each shape of diagram the program has
;; (generated with its rules), at its vertices' objects and its edges' arrows. (Split f t) is the
;; split of an arrow f of the base into t, the variant of its parts (the pullbacks of f along the
;; injections); its rules, its type among them, are generated with the shape of the parts, at
;; each form of t, so that each is typed as the recipe's are.
(sort Dia)
(constructor Lim (Dia) Ob)
(constructor Colim (Dia) Ob)
(constructor Split (Arr Ob) Arr)
"#

end Lawvere.Lang
