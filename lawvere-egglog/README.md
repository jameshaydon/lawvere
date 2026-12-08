# lawvere-egglog

An experiment for a new version of Lawvere, written in Lean 4. The language is point-free and
more abstract than the first: arrows in a context (the Reader's) are built in, and a theorem is
an equation between two arrows, proved by [egglog](https://github.com/egraphs-good/egglog). It
proves, for example, that a point-free radix sort is equal to tree sort
([gibbons.lw](examples/lang/gibbons.lw)) and that reversing a list twice is the identity
([reverse.lw](examples/lang/formal/reverse.lw)). Start with [tour.lw](examples/lang/tour.lw);
the source forms are in [SYNTAX.md](LawvereNext/Lang/SYNTAX.md).

```
lake build                                        # Lean 4.34, no dependencies
scripts/build-egglog.sh                           # egglog 3.0.0 into .tools/ (or set LAWVERE_EGGLOG)
lake exe lawvere prove examples/lang/gibbons.lw   # also: check, run, certify
just check                                        # the tests
```
