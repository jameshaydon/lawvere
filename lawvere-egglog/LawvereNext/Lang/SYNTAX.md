# Source forms

S-expressions: atoms, numerals, strings in double quotes (read, not yet used by any form), lists
in parentheses, comments from `;` to the end of the line. Read by SExp.lean and Read.lean;
checked by Check.lean; run by Eval.lean.

- `lake exe lawvere check <file>` prints the canonical checked form, and what is not decided:
  each law as stated, and each law at each model with its two translated sides.
- `lake exe lawvere run <file>` prints the value of each `eval` and `test` item, in order, then
  each law at each model as tested on samples.
- `lake exe lawvere prove <file>` prints one line for each theorem, in order: see "Theorems".
- `lake exe lawvere prelude` prints the egglog prelude that every emitted theory starts with.

## Names

- A name is an atom with no dot at either end. A label is a name or a numeral; the numeral `01` is the label `1`.
- Object symbols and aliases share one namespace per sketch; so do arrow symbols and definitions, where `id` cannot be declared; laws have their own.
- A name may contain dots inside: `List.cons` is the constructor `cons` of the data type `List`.

## Object expressions

- `o`: an object symbol or an alias of the sketch. An alias stands for its expression; it is no new object.
- `(record (l A) …)`: the record of a row; `(record)` is the unit.
- `(variant (l A) …)`: the variant of a row; `(variant)` is the empty one.
- `(tuple A B …)`: the record `(record (1 A) (2 B) …)`.
- `(=> P B)`: the exponential, the object of arrows from P to B.
- `X`: an object variable that the definition or theorem lists.
- `(lim D)`, `(colim D)`: the limit and the colimit of the diagram D, a name declared by `dia`
  (in the sketch, the one it extends, or at the top level) or one written in place,
  `(diagram (vertex l A) … (edge s t f) …)`. Two diagrams are the same when they have the same
  vertices and the same edges as written; their names do not matter. A diagram with no edge is
  the discrete case: its limit is the record of its vertices, its colimit their variant.
- `(T A …)`: the data type `T` of the file at objects, one for each parameter; `T` alone when it has none.
- The order of a row's entries is not data. A label twice in one row is an error.

## Arrow expressions

Every arrow expression is checked in a context, an object `E`: an arrow in context `E` from `A`
to `B` is, by `run`, a base arrow from `(tuple E A)` to `B`. The context of a definition is the
empty record unless it states one; every former below types all its parts in one context and
has the same laws in every context. A name declared in the empty context (a symbol, a
definition, a constructor, a numeral) is usable in any context: the checked term records that
weakening and prints the name as written.

- `id`: the identity.
- `s`: an arrow symbol, or a definition made earlier in the sketch, in the sketch it extends, or at
  the top level.
- `(seq f g …)`: f, then g, …; `(seq)` is the identity.
- `.l`, or `(proj l)`: the projection of a record at l.
- `(tupling (l f) …)`: into a record, one leg for each of its fields, all from one source.
- `l.`, or `(inj l)`: the injection of a variant at l.
- `(cases (l f) …)`: out of a variant, one leg for each of its alternatives, all to one target.
- `(from A f)`: f, with its source given as A. `(to B f)`: f, with its target given as B.
- `3`: a numeral, the constant arrow from `(record)` into an object bound to the host type Int.
- `c`, or `D.c`: the constructor c of the data type D, an arrow symbol at the instantiated type.
- `(fold T a)`: the fold out of the data type `T` of the file at any objects, for an algebra `a`: an
  arrow into B from the body of `T` with B in place of `T`, usually `(cases (c f) …)`. B is any
  object: an exponential, a record, and the fold may be in a context.
  `(fold T (c f) …)` is `(fold T (cases (c f) …))`.
- `(map T f …)`: the action of `T` on arrows, one for each parameter, from `(T A …)` to `(T B …)`.
- `(fold N (c f) …)`: the fold out of the object N that a data type defines, into any object B:
  one leg for each constructor of the data type, from the constructor's domain with B in place
  of N. For a data type that defines several objects there is a target for each, the legs have
  each in place of its object, and the fold out of N is the component at N.
- `ask`: the generic point of the context `E`, from any object to `E`.
- `(run f)`: for f from A to B in context E, the base arrow from `(tuple E A)` to B, the transpose.
  Its inverse is no form: g is `(seq (tupling (1 ask) (2 id)) g)`. Supplying a context is a
  tupling into the pair: `(seq (tupling (1 e) (2 a)) (run f))`; a body that also needs the
  ambient context is handed `ask` in the pair.
- `(sub u f)`: for u a base arrow from the context E to E', and f in context E', f reindexed into
  context E.
- `(curry f)`: for f from `(tuple A P)` to B, the arrow from A to `(=> P B)`. `ev`: from
  `(tuple (=> P B) P)` to B.
- `(leg D l)`: from `(lim D)` to the object of the vertex l; `(coleg D l)`: from that object into
  `(colim D)`. `.l` and `l.` are the same at a limit or a colimit found from their ends.
- `(mediate (cone D (l f) …))`: the mediating arrow of a cone over D, from the legs' common source
  into `(lim D)`; `(mediate (cocone D (l f) …))`, of a cocone, out of `(colim D)`. Legs may be
  omitted: those given, followed along the edges in the order written (against them for a
  cocone), determine a leg at every vertex they reach, an edge used so owing nothing; every other
  edge `(edge s t e)` owes `(seq f_s e) = f_t` for a cone, `(seq e f_t) = f_s` for a cocone. A
  vertex not reached is an error. The checker prints the full cone. A cone may have legs in a
  context; what it owes is then an equation in that context. A cone that owes is written in a
  definition or a theorem's side, not in a law, an edge, a model's image, `eval` or `test`.
  `tupling` and `cases` are the discrete case and refuse a diagram with edges.
- `(split f)`: for f a closed arrow from A into a variant, the arrow from A into the variant of
  its parts, the part at l being `(lim (diagram (vertex x A) (vertex y B_l) (vertex o V) (edge x o f)
  (edge y o l.)))` for the alternative l of object B_l of the variant V. It owes nothing.
- `(at M f)`: f an arrow expression of the source of the model M, checked there on its own,
  in a context E found from it; the whole is f at M, an arrow of the target of M between the
  images of the ends of f. Its context: that of the arrows of M (the model's `(in Γ)`) when E is
  the empty record; the image of E when the model's arrows are base arrows; their tuple
  otherwise.
- `(at ((s e) …) d)`: the definition d at the model written in place. Its source is the sketch d
  is made in (d is a definition this sketch sees, else the only one of that name, or `S.d`);
  each listed symbol goes to its image, an object or an arrow expression of this sketch, and
  every other symbol to the symbol of the same name here. The images are in the current context
  (in the empty one when d has a context of its own, the whole then in the image of it).

## Declarations

- `(sketch S item …)`: a sketch; its items are checked in order, each against those before it.
- `(extend S' S item …)`: the sketch S, of symbols only (no law, host or data type), with further
  object symbols, arrow symbols and aliases. It has S's symbols, which are S's own (the prover
  writes them as S's), and sees S's definitions.
- `(over S item …)`: further aliases, definitions, data types, theorems and admissions over the
  sketch S declared earlier.
- `(data T (X …) A)`: the data type `T` as a functor of its parameters: the initial algebra of
  its body `A`, a variant in which `(T X …)` may occur, at these parameters only. Each
  alternative `c` is a constructor, `c` or `T.c`, from its object to `(T X …)`, at every instance.
  The body is built from the parameters, records, variants and data types: no object symbol.
- `(def …)`, `(ar d … f)`, `(alias …)`, `(theorem …)` and `(admit n)` at the top level are items
  over the sketch with no name, which has no symbols. Its aliases and definitions are usable in
  every sketch.
- `(host S (ob o T) … (ar s e) …)`: the host of S, once: each object symbol at a host type,
  each arrow symbol at a host entry, whose type must be the symbol's with the host types in
  place of the object symbols. The host types and entries are a fixed table (below). A law
  of S becomes a claim about the host, tested like a law at a model.
- `(model M (-> S T) (ob o A) … (ar s f) …)`, or `(model M (in Γ) (-> S T) …)`: each object symbol
  of S at an object expression of T, each arrow symbol of S at an arrow expression of T between
  the images of its ends, in the context Γ if given. `morphism` is accepted for `model`.
  S has no host and no data type free on a sketch. Each law of S is owed by M: an obligation,
  tested on samples (from the tuple of Γ and the law's source, in a context), so T is hosted
  unless S has no law.
- `(eval S f)`: f a closed arrow of the hosted sketch S, from `(record)`; its value is printed.
- `(test M n f)`: f a closed arrow into the source of the law n that the model M owes (M a
  model, or a hosted sketch for its own laws); the two sides of the law at that sample are
  printed, and whether they agree.
- Items:
  - `(ob o …)`: object symbols.
  - `(ar s (-> A B))`: an arrow symbol from A to B.
  - `(law n (= f g))`, or `(law n (-> A B) (= f g))`: a law; the two sides have one type, found or given.
  - `(alias N A)`: N stands for the object expression A.
  - `(def d (-> A B) f)`: d is the arrow expression f from A to B, usable by later items.
    `(def d (X …) (-> A B) f)` lists its object variables: they are rigid while d is checked,
    and each use of d is at an instance, found from its ends. `(def d (in E) (-> A B) f)`: d is
    in context E, and is used in that context. `(ar d … f)` is the same.
  - `(theorem n (= f g))`: an equation owed. After the name, in this order and each optional:
    `both` or `norule`; object variables `(X …)`; the type `(-> A B)` of the sides. With more
    sides, `(= f₁ f₂ … fₖ)`, it is a chain: each adjacent equation is a step, and the theorem is
    `f₁ = fₖ`.
  - `(admit n)`: the theorem or definition n, stated before, is accepted without proof.
  - `(dia D (vertex l A) … (edge s t f) …)`: the diagram D, vertices labelled, each at an object,
    edges each an arrow of the empty context from the object of its source to that of its target.
    A diagram mentions no object variable: one over parameters is declared in a sketch. A data
    type may not occur in a vertex or an edge of a diagram in its own body, the edges of a diagram
    in a data type's body name no definition, and a data type free on a sketch has no diagram in a
    constructor's domain, its parameters put in.
  - `(data D (free F (p A) …) (at s))`, or `(at (s N) …)`: the data type D, free on the sketch F,
    in a hosted sketch. Each object symbol of F is a parameter, given an object expression A,
    or a sort that D defines, listed after `at` with the name N of the new object; a bare `s`
    names it D. F has no laws and no arrow into a parameter or into an object expression. The
    sketch gains the objects N and, for each arrow symbol c of F, the constructor `D.c`.

## Theorems

`lawvere prove <file>` takes the theorems in the order they are stated. For each:

1. If it is admitted: `admitted, not proved`.
2. Its sides are run on the samples of its source, where both run (a hosted sketch, or data
   types alone; an object variable is sampled at Int; into an exponential, applied at samples of
   its argument; two functions are never compared). A sample at which they differ:
   `refuted by a sample: at v, left x, right y`, and the prover is not asked; for a chain,
   `not proved (step i of k is refuted by a sample: …)`. `--no-samples` skips this step: every
   theorem is given to the prover.
3. Everything declared before it is emitted as an egglog theory (Emit.lean; `--keep DIR` leaves
   the files in DIR): the prelude, then by a fixed recipe the data types, the definitions, the
   laws, and the theorems proved so far, as rules. Every emitted arrow is typed first, and one
   that does not have its declared type is not emitted. egglog 3.0.0 runs it under a limit of
   120 s and 16 GB; it is found through `LAWVERE_EGGLOG`, or at `.tools/egglog/bin/egglog` in the
   working directory or above. An equation into an exponential is compared uncurried.
4. If that does not prove it: induction, on each component of its source (a field of a record,
   at any depth, or the source itself) that is of a data type, in order. For each constructor, a
   step in its own egglog file: an opaque stage, a symbol from it into each field of the
   constructor, the statement after the constructor applied to them, and as hypotheses the
   statement at each field that is the data type itself, every other component and the stage
   free. The first component whose steps are all proved proves it. A field that holds the data
   type under another data type gets no hypothesis.
5. The line: `proved (round r, t ms)`, with `, by induction on .l: cons round a, nil round b`
   when by induction (r the largest); or `not proved (why, t ms)`, where why is that the search
   saturated, or the bound of 12 rounds, the time limit or the memory limit was reached, followed
   by each induction tried and its first step not proved. A limit says after which round it was
   reached (`after round 3`), and with `--keep` in which file. Not proved is never refuted. A chain
   `(= f₁ … fₖ)` is proved step by step and says `chain of k-1 steps: 1 round a…; 2 round b…`.
6. A theorem that is proved is a rule for those after it: left to right (for a chain, from its
   first side to its last); both ways with `both`; not at all with `norule`. A direction whose
   left side would be a bare variable is left out, and so is one whose right side has a
   component of the head or a symbol that its left side does not match (it would hold at every
   arrow of that type); the line says when there is no rule, or none in one direction of `both`.
   The same goes for each direction of an induction hypothesis, which also holds as a fact at
   the generic element of its source. A component of the head that the left side does not type
   is asked to have an arrow into it from the stage. A theorem over a sketch with no law and no
   host holds at every model of the sketch: its rule has the sketch's symbols as variables.
   Object variables are variables of the rule. A rule that makes a value a map of a map of
   itself (map f, then map g, is the identity) stops map composition through that value, as a
   cycle is not matched again: a statement that needs that composition is proved with the
   lemma marked `norule`.
7. A theorem proved only with admitted ones says `; with the admitted a, b` (all those stated
   before it). With `--keep`, a statement or a definition whose retry with the admitted ones failed
   too says what that retry gave first: `name: with the admitted, not proved (…); not proved (…)`.
   One proved over a hosted sketch with laws says `; with the hosted laws S.a, S.b (trusted of the
   host, not proved)`: the laws of its sketch that were rules in its theory, conservatively all of
   them whether the proof used them or not, since a law of a host is trusted of the host and only
   tested on samples, by `lawvere run`. A definition admitted there says the same, and so does a
   statement that follows with those not proved. A law of a sketch with no host is a hypothesis of
   what is proved over it, and is not listed. A theorem not proved that is proved when those
   stated before it and not proved are assumed says `; it follows with a, b, not proved` (that
   run has 10 s and 4 GB, or the limits given, if smaller).

Definitions are taken in the same order. One whose cones or cocones owe equations is admitted
only when all are proved, in order (samples first, then the prover, then induction), each with
what the inner cones before it gave: `name: admitted (owes …)`, `name: not admitted (…)` with the
first equation not proved, or `name: admitted, not proved` for `(admit name)`. A definition not
admitted gives the prover nothing, and neither does any definition that uses it
(`not admitted: it uses …`); a theorem that uses one is not run (`not run: it uses …, which is not
admitted`), so that its mediating arrow never occurs in a goal. A theorem's own cones are posed
first. A theorem that uses an admitted definition says so, as for an admitted theorem.

A sample of a limit with edges is a record of its vertices at which every edge holds, where that
can be decided; of a colimit, a representative at a vertex. Two values of a colimit with edges are
never compared: a statement into one is never refuted by a sample. A statement over a sketch with laws
and no host, or with an arrow symbol into an object that may be empty (a limit with edges, the
empty variant), is not run on samples: there may be no model for a sample to be one of. A use, at
a model of a sketch with laws, of a definition holding a cone that owes something is not run: what
it owes was proved from the laws, which a model is only tested for. What a declaration owes is
posed from what is proved; when that fails and something is admitted, again with it, and the line
then lists every admission.

What the prover covers: records, variants, the booleans, exponentials (functions
uncurried away: a function kept in data or chosen by a case is curried and compared only
uncurried), arrows in a context, data types of the file and their folds at any carrier (in a
context; into an exponential only in the empty context), `map`, definitions, models with images
in a context at definitions of the empty context, limits and colimits of diagrams with edges
(by the shape of the diagram: the legs, the injections, the mediating arrows of admitted cones and
cocones, comparison after the legs at its roots and after the injections at its sinks, one or two
sinks), and a split into a variant of two alternatives. Every rule written into a theory is typed
first, its patterns by unification, the prelude's as the recipe's (no rule of the prelude is trusted
untyped: those that move an arrow at a stage ask for the stage by a typing premise, since a type does
not record a stage); one that is ill typed is not emitted, and the line says so. Numerals of the host are not emitted; neither
is a definition in a context that is into an exponential, nor one into an exponential at a model
in a context, nor `at` a model in a context of an expression in a context, nor of an expression
holding a `run` other than inside a definition. A line not proved names what before it could not
be emitted.

## Names with several declarations

Constructors are declared under their full names `D.c`, and `c` alone stands for any of them,
and for a symbol or definition `c` declared before. Such a name is resolved by its ends, as an
injection is by its variant: the declarations never share a target. So are numerals when
several objects are bound to Int. When the ends do not decide, the checker says so and lists
the declarations; `from`, `to` or the full name decides. After a data type declares `c`, no
definition may be named `c`.

## The host

The only trusted part of the evaluator, in Value.lean.

- Host types: `Int`.
- Host entries, with l and r the fields of their source:
  - a numeral `n`: `(-> (record) Int)`;
  - `Int.add`, `Int.sub`, `Int.mul`: `(-> (record (l Int) (r Int)) Int)`;
  - `Int.le`: `(-> (record (l Int) (r Int)) (variant (false (record)) (true (record))))`.

## Values and samples

- A value prints as a numeral, `(record (l v) …)` with the fields in canonical order, `(l. v)` for
  a variant, `(c v)` for a constructor of a data type.
- A law at a model is tested on samples of its source: of Int, `5 0 1 -1 2 3` in that order; of
  a record, every combination of its fields' samples; of a variant, those of each alternative;
  of a data type, its terms of depth at most 3 with the first two samples of Int inside. At
  most 1000 samples per law. "holds on n samples" is a test, not a proof.

## When an end must be written

The ends of every sub-expression are found from the declared ends of the definition or law, the
types of the symbols and definitions used, and the rows that cones and cases spell out. A
projection needs its source record from elsewhere, an injection its target variant, an
identity or an empty cone either end. When nothing gives it the checker says which end of which
sub-expression, and `from` or `to` there, or the type on the law, supplies it.
`(seq some. (tupling))` needs `(to Maybe some.)`; `(seq some. (cases (none f) (some g)))` does not.

## Models in place, hosted laws and what is owed

- An application at a model in place, `(at ((s e) …) d)`, is a reference made where it is written:
  the objects found for `d`'s variables are the caller's, and only the symbols of `d`'s sketch are
  read through the model. A definition of the sketch being declared may be used so within it.
- A verdict over a hosted sketch with laws lists them (`; with the hosted laws …`).
- `lawvere check` prints, after the declarations, each equation a definition's or a theorem's cones
  owe and each definition or theorem that uses one owing something (`; not decided: …; not admitted
  until lawvere prove proves it`); `lawvere run` marks a value computed through such a definition.
- A definition holding or reaching a cone or cocone that owes something, proved from a law of its
  sketch placed before it, holds only at its sketch's own symbols: the prover types and unfolds it
  only there, and at no other model.

## Examples

```
(sketch Monoid
  (ob carrier)
  (ar one (-> (record) carrier))
  (ar mul (-> (record (l carrier) (r carrier)) carrier))
  (law assoc (-> (record (x carrier) (y carrier) (z carrier)) carrier)
    (= (seq (tupling (l (seq (tupling (l .x) (r .y)) mul)) (r .z)) mul)
       (seq (tupling (l .x) (r (seq (tupling (l .y) (r .z)) mul))) mul)))
  (law unitL (= (seq (tupling (l (seq (tupling) one)) (r id)) mul) id))
  (law unitR (= (seq (tupling (r (seq (tupling) one)) (l id)) mul) id)))

(sketch ListAlg
  (ob elem list)
  (ar nil (-> (record) list))
  (ar cons (-> (record (head elem) (tail list)) list)))

(over ListAlg
  (alias Maybe (variant (none (record)) (some elem)))
  (def single (-> elem list) (seq (tupling (head id) (tail (seq (tupling) nil))) cons))
  (def toList (-> Maybe list) (cases (none nil) (some single)))
  (def viaMaybe (-> elem list) (seq some. toList)))

(sketch Arith
  (ob int)
  (ar zero (-> (record) int))
  (ar add (-> (record (l int) (r int)) int)))
(host Arith (ob int Int) (ar zero 0) (ar add Int.add))

(model IntAdd (-> Monoid Arith) (ob carrier int) (ar one zero) (ar mul add))
(eval Arith (seq (tupling (l 3) (r 4)) (at IntAdd mul)))       ; 7
(test IntAdd unitL 5)                                       ; left 5, right 5: holds

(over Arith
  (data List (free ListAlg (elem int)) (at list))
  (def sum (-> List int) (fold List (nil zero) (cons (seq (tupling (l .head) (r .tail)) add))))
  (def append (-> (record (l List) (r List)) List)
    (seq (tupling (1 .r) (2 .l)) (run (fold List (nil ask) (cons cons))))))
(eval Arith (seq (tupling (head 1) (tail nil)) cons sum))      ; 1
```

The files under examples/lang/ are the complete programs; EvalTests.lean pins their output.

## Free models of sketches with laws

- `(extend S' S item …)` of a sketch with laws: the extension has S's laws, and may add laws.
- `(data T (X …) (free F (p X) …))` at the top level: the free model of the sketch F with laws,
  each parameter sort of F (one no arrow symbol goes into) given an object variable of T, its one
  other sort the object `(T X …)`. Every arrow symbol of F goes from a record of sorts (or a sort)
  to a sort; every law of F is between terms of the symbols (identities, composites, projections,
  tuplings) from a record of sorts into the defined sort, never into a parameter. The
  constructors are `T.s` for the arrow symbols, by their full names only. A value of T is an
  unnormalised term: `lawvere run` folds it, and samples never compare two.
- `(model M (-> S T) …)` between sketches, when S has laws, T has no host and a data type is free
  on S (declared before): a symbol not listed goes to the symbol of its name, which T must have
  from S. M owes each law of S at its images, over the generic model of T; `lawvere prove` poses
  them (samples, the search, induction) and prints `M: admitted (owes …)` or `M: not admitted (…)`;
  what uses a model not admitted is not admitted, or not run.
- Model expressions, where a model is expected: `id`, the generic model of the sketch around; a
  declared model into the sketch around, standing for itself at its generic model; `(T A …)`, the
  free model of a data type at objects; `(seq M … K)`, the reduct of K along each declared model.
- `(fold T K)`: the fold out of a data type free on F into the model K of F, from T at K's objects
  for the parameters into K's object for T's sort. `K` is `id`, a name or `(seq …)` of those; a
  free model inside it is written with `at`: `(at (List X) (fold List Bad))`.
- `(at K f)`, K a model expression written as a form `(T A …)` or `(seq …)`: f, an expression of
  K's sketch on its own, at K.
- An arrow into a free model, a definition whose body is `(at (T A …) φ)` with φ from an object of
  the parameters into T's sort, owes its specification over T's sketch,
  `(seq (at (T x …) φ) (fold T id)) = φ`: `name: admitted (owes its specification: …)`. Proved, it
  is a rule: the definition, then the fold into any lawful model, is φ at that model.
- `(realises n (-> A B) (code c) (meaning f) (input a) (output b))`, an item (the type optional):
  the square `c ; b = a ; f`, proved like a theorem, by the driver's induction among the rest, and
  then a rule from left to right only.
- `(project n (use r …) (rep T R (read a) (store s)))`, an item: owes `s ; a = id`, and names what
  `lawvere run --using n FILE` executes: in each value asked for, the meaning of each realisation
  used, when it is a definition, at an instance of the realisation's (its sketch's object symbols
  standing for any object when it has no host, and only for themselves, in a value over that
  sketch, when it has one), is stored, computed by the code and read back. `run --using` proves the
  file first, and runs only when the projection and every realisation it uses are proved, none
  with what is admitted; a projection over a sketch with laws, or a realisation over one with
  arrow symbols, is not run.
- A sketch with an arrow symbol into a free model with laws is not sampled: the free model may be
  empty.
- The prover, in a file with a data type free on a sketch: models are terms; the laws and the
  theorems of a sketch with laws and no host are rules at each of its lawful models (the generic
  model is lawful in what is stated over the sketch, a free model by construction, a reduct along
  an admitted model when the model reduced is); a fold is typed only into a lawful model and is a
  homomorphism from the free model; homomorphisms compute at constructors; uniqueness on the
  constructors out of the parameters, a homomorphism earned by its equations when uniqueness asks,
  and the self test (a goal into a free model at the statement's root, legs or uncurried
  components, asked after the fold of the free model into itself) are by demand; two models at the
  same objects are asked to have equal images. An equation into an exponential is posed curried.
  A file without such a data type has none of these rules.

## The formal kernel

A file that declares a functor is a file of the formal kernel: `lawvere check` and `lawvere prove` read
it with a checker and an emitter of their own (`LawvereNext/Lang/Formal.lean`, `Schema.lean`,
`FormalProve.lean`); `--formal`, before the file, sends any file there. Every other file is read as above.
Its examples are `examples/lang/formal/`, replayed by `scripts/test-formal.sh`.

- A context is a category: `Base`, built in, whose objects are the objects; or the models of a sketch,
  whose arrows are homomorphisms. The top level is `Base`, or the category the item's ends name (a model
  or a functor from the models of S); `(over S …)` is the models of S, and brings S's sorts into scope.
- Functor expressions, each from a category to a category: `id`; a sort of the current category's sketch,
  from its models to `Base` (in a composite, the current category is where the parts before it go);
  a declared model `M` of `(-> S T)`, the reduct, from the models of T to those of S; a functor's name;
  `(free T p)`, from `Base` to the models of T, for a sketch T with exactly one parameter sort p (a sort no
  arrow symbol goes into) and the conditions of `data … free`; `(seq F G …)`, F then G; `(record (l F) …)`,
  `(variant (l F) …)`, `(tuple F …)` of functors into `Base`, and so a closed object. `(=> P B)` is refused:
  a function space has no action on homomorphisms. A name with two readings at a point is an error.
- Two functor expressions are compared by a normal form: composition goes inside a row; then each word of
  given functors is rewritten, the leftmost place first, by `(free T p)` then `p` is `id`, by a model then a
  sort it sends to a sort is that sort, and by each equation between functors stated before, from its
  longer side to its shorter. What an item's typing used of the stated equations, of the models and of the
  definitions is recorded with it.
- `(functor N (-> C D) F)`: N names F, from C to D, each `Base` or a sketch. A functor's name is not a
  sketch, a sort, an arrow symbol or a model, whichever is declared first; no sketch is named `Base`, and no
  model or sort `id` or `Base`. A functor's word is read under the equations stated where it is used.
- The type of a `def` or a `theorem` is `(-> F G)`, two functors from the item's context into one
  category. No object variables and no `(in E)`. The arrow formers: those above (`id`, names, `seq`,
  projections, `tupling`, injections, `cases`, `from`, `to`), and
  - `(at F a)`: a, an arrow of the category F goes into (an arrow symbol there, a definition made there,
    or any expression), at F: from `(seq F A)` to `(seq F B)`;
  - `(map G a)`, G a name or a functor expression made of sorts, models and free functors: G at the arrow
    a, from `(seq A G)` to `(seq B G)`; at a record or a variant it is written out;
  - `(lift t)`: the mediator of the free functor of T along p, from `(seq A (free T p))` to K for t from A
    to `(seq K p)`, K into the models of T; its ends come from the item's type, `from` or `to`.
  A tupling or a case is of arrows between functors into `Base`. The checker finds ends from the left and
  the right of a composite; a part between that it cannot type from both its ends asks for `(from A f)` or
  `(to B f)`.
- `(theorem n (= F G))` with no type is between functors: two words of models and sorts (no free functor
  and no row) into the models of one sketch T, whose images of T's sorts are equal by form, and whose sides
  differ in length. It owes, for each arrow symbol s of T, `(= (at F s) (at G s))`, which `check` prints.
  Proved, it is used from its longer side to its shorter by what follows, and in the prover it is a union of
  the two functor terms; it takes no `both` or `norule`. An equation is known by its theorem's sketch and
  name.
- A model in such a file whose source a functor `(free S p)` of the file is free on, into a sketch with no
  host, is a model between sketches: its unbound symbols go to themselves. Every model's images are sorts,
  rows and arrows of the forms above, in the empty context. Sketches
  have sorts, arrow symbols between sorts and rows of them, and laws of those forms. Not in such a file:
  `data`, `host`, `eval`, `test`, aliases, `fold`, `=>`, `curry`, `ev`, `ask`, `run`, `sub`, diagrams with
  edges, `realises`, `project`.
- `lawvere prove`, in the order of the file: a model owes its source's laws at its written images, posed
  at the generic model of its target before the model is in any theory, `M: admitted (owes …)` or
  `M: not admitted (…)`; a theorem between functors owes its equations, posed before its own equation is in
  any theory, `n: proved (owes …)`; a theorem between arrows is posed at the generic object of its context,
  each step of a chain; a definition owes nothing of its own. What uses a model not admitted, an equation
  not proved or a definition not admitted is not posed: `not run: it uses X, which is …`,
  `not admitted: it uses X, which is …`. `(admit n)` of a theorem, `both`, `norule` as before; a definition
  is not admitted, owing nothing.
- The prover's input, built as data and printed by one printer: the core (categories, given functors and
  their action on composites, typing, the category of every object); the schema of four rules (compute,
  fuse, identity, extensionality by demand) with the former's action on arrows, once for each record and
  variant shape and each free functor; from each sketch its sorts, its symbols with their squares along
  homomorphisms and its laws as rules at typed arrows into their source and at the source itself; from each admitted model its
  images and the unions of its strict equations of sorts; from each proved theorem a rule at every object
  of its context, and at each sort of its target for one between homomorphisms. The only object said to be in
  its category is the statement's generic object. Every rule is typed by sort and category before it is
  printed.
- Each search has 20 rounds (`--rounds N` sets them), and the limits of time and memory as before. A search
  not proved says `the search saturated` only when egglog's report shows that the round after the bound
  changed nothing; otherwise `the bound of N rounds was reached`, or the limit it met.
