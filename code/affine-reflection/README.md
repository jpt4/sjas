# Affine reflection with primitive checking

The current model is the **raw-code machine**, with primitive executable
checking, raw program/type inputs, and specialized H0/H1 certificate packages.
The checker and evaluator are the same Lean definitions used by the
whole-system proofs. This is an executable analogue of self-justification;
it does not implement Willard's internal arithmetic proof predicate. Read the
[construction and completion audit](../../docs/log/2026-11-27-raw-self-justifying-machine.md).

From this directory, using the installed Lean 4.32.1 toolchain:

```sh
LEAN_PATH=. ~/.elan/bin/lean +leanprover/lean4:v4.32.1 -o RawMachine.olean RawMachine.lean
LEAN_PATH=. ~/.elan/bin/lean +leanprover/lean4:v4.32.1 -o RawChecks.olean RawChecks.lean
LEAN_PATH=. ~/.elan/bin/lean +leanprover/lean4:v4.32.1 --run RawDemo.lean
```

The demo checks the checker's own instruction, seals H1, runs a checked
checker to check H1, uses a sealed program, and rejects a purported Bot
certificate. Kernel theorems cover arbitrary inputs, not just these demos:
checker H0/H1, exact representation of certificate packages, preservation,
progress, and termination/correctness of the implemented evaluator.

The checker is a primitive structural algorithm. H0/H1 are encoded by
negating finite counterexample packages; arbitrary dependent quantifier
syntax and source-level self-hosting of the checker are outside this model.
The axiom audit uses only propext and Quot.sound. See
[`validation-raw.txt`](validation-raw.txt) for the complete validation run.
The [self-hosting comparison](../../docs/log/2026-11-28-affine-reflection-self-hosting-comparison.md)
distinguishes this result from pure-BCKI compilation, Willard's arithmetic
self-justification, and verified replacement of an agent's checker.

The [design review](../../docs/log/2026-11-28-affine-reflection-design-review.md)
adds kernel-checked counterexamples to trusting a checker's type or self-test,
a precise acceptance-refinement condition, an equivalent constant-result
implementation of `checkPair`, and Lean typing for every state of the W loop.
It also tightens the still-unmet BCKI compilation criterion.

The [self-hosting obstruction review](../../docs/log/2026-11-29-affine-self-hosting-obstructions.md)
goes further: a pure BCKI body cannot have the current checker type, and a
finite-model argument excludes uniform reencodings at fixed simple types.
`SelfHosting.lean` proves the native-interface and finite-factorization
obstructions; the note states the separate semantic argument and its scope.
Full checking with arbitrary untyped or type-indexed encodings remains unresolved.

The [dual syntax experiment](../../docs/log/2026-11-29-dual-syntax-bcki.md)
establishes a positive component: a fixed pure BCKI program compares arbitrary
finite trees and every actual type code, using paired constructor and matcher
views. Lean proves the affine compiler, comparison reductions, canonical
round-trip decoding, and linear encoding size. This is not a complete checker;
inconsistent views can give misleading answers. The original machine stays
unchanged.

```sh
LEAN_PATH=. ~/.elan/bin/lean +leanprover/lean4:v4.32.1 -DwarningAsError=true -o Bcki.olean Bcki.lean
LEAN_PATH=. ~/.elan/bin/lean +leanprover/lean4:v4.32.1 -DwarningAsError=true -o DualSyntax.olean DualSyntax.lean
LEAN_PATH=. ~/.elan/bin/lean +leanprover/lean4:v4.32.1 -DwarningAsError=true -o DualTypes.olean DualTypes.lean
LEAN_PATH=. ~/.elan/bin/lean +leanprover/lean4:v4.32.1 -DwarningAsError=true BckiChecks.lean
LEAN_PATH=. ~/.elan/bin/lean +leanprover/lean4:v4.32.1 -DwarningAsError=true DualSyntaxChecks.lean
LEAN_PATH=. ~/.elan/bin/lean +leanprover/lean4:v4.32.1 -DwarningAsError=true DualTypesChecks.lean
python3 -m unittest -v test_dual_syntax test_machine
```

Build `RawMachine.olean` first as above. See the
[validation record](validation-dual.txt) for the complete dependency audit.

```sh
LEAN_PATH=. ~/.elan/bin/lean +leanprover/lean4:v4.32.1 -DwarningAsError=true -o SelfHosting.olean SelfHosting.lean
LEAN_PATH=. ~/.elan/bin/lean +leanprover/lean4:v4.32.1 -DwarningAsError=true SelfHostingChecks.lean
```

To check the review additions after building `RawMachine.olean`:

```sh
LEAN_PATH=. ~/.elan/bin/lean +leanprover/lean4:v4.32.1 -DwarningAsError=true -o Decrease.olean Decrease.lean
LEAN_PATH=. ~/.elan/bin/lean +leanprover/lean4:v4.32.1 -DwarningAsError=true -o Soundness.olean Soundness.lean
LEAN_PATH=. ~/.elan/bin/lean +leanprover/lean4:v4.32.1 -DwarningAsError=true -o RawReview.olean RawReview.lean
LEAN_PATH=. ~/.elan/bin/lean +leanprover/lean4:v4.32.1 -DwarningAsError=true -o UnsafeTyping.olean UnsafeTyping.lean
LEAN_PATH=. ~/.elan/bin/lean +leanprover/lean4:v4.32.1 -DwarningAsError=true ReviewChecks.lean
```

See [review validation](validation-review.txt) and the
[initial failing acceptance checks](validation-review-red.txt). The safe
machine's definitions and operational rules are unchanged by this review.

## Original minimal core

A concrete combinator calculus with primitive typed unquotation and a
four-step inconsistency loop when duplication is added. The complete design,
proofs, and limitations are in the
[research note](../../docs/log/2026-11-27-affine-reflection.md).

Run with Python 3.12 (standard library only):

```sh
python3 machine.py
python3 -m unittest -v test_machine
```

Check the declarative metatheory with Lean 4.32.1, core only:

```sh
lean +leanprover/lean4:v4.32.1 -o Decrease.olean Decrease.lean
LEAN_PATH=. lean +leanprover/lean4:v4.32.1 Soundness.lean
```

`Decrease.lean` proves strict size descent and strong normalization for every
finite term, and an infinite run after adding W. `Soundness.lean` proves
preservation, progress, consistency, and the typed H0/H1 combinators for the
whole declarative language. The printed axiom lists contain only `propext`
and `Quot.sound`; H1 needs neither. There is no `sorry` or classical choice.

`machine.py` implements finite syntax, an external unification-based type
checker, rewriting, and affine bracket abstraction. Python inference has
tests but **no verified refinement theorem** to Lean's declarative relation.
That original object language has typed quotations, not a raw-code checking
instruction. Its H1 is a type-indexed schema. The raw-code extension adds an
annotated primitive checker and a single runtime-typed evidence package; it
does not rely on the original Python inference implementation. General
internal formulas about checking and source-level self-hosting remain absent.

The tests cover all eight safe contraction rules, all primitive typing
schemes, composition and self-interpretation, both typed consistency
combinators, malformed types, rejection of W even under quotation, the
unsafe four-step cycle, and all 3,050 trees of at most five nodes over the
ten-constant alphabet. Exactly 665 of those trees are typable. Enumeration
is a regression check; the all-size consistency theorem is in Lean.

Coverage is not total: defensive failures for malformed Python-host objects,
some abstraction-helper paths, and the printable demo are not all exercised
by unittest. The separate demo command exercises the printing path. These
are documented implementation gaps, not assumptions of the formal theorem.
