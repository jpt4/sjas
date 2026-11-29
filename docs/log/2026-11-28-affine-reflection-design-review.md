# Review of affine reflection and the self-hosting explanation

Date: 2026-11-28. Branch: `research/affine-reflection`.
Reviewed implementation: `3185da01`; previous comparison: `99602052`.
This review adds proofs and clarifies scope without changing the safe
machine's syntax, checker, or operational rules.

**Follow-up (2026-11-29):** the
[self-hosting obstruction review](2026-11-29-affine-self-hosting-obstructions.md)
now rules out a pure BCKI body at the current checker type and, by a finite-model
argument, uniform encodings at fixed simple types with observable Booleans.
The broader untyped encoding problem remains open. The contract below must
be read with these newly established restrictions.

## What survives the review

The whole-machine consistency theorem is about the actual executable Lean
checker. Its preservation proof covers every primitive, including checking
and sealing; termination uses strict descent of expanded term nodes. No
counterexample or missing preservation case was found in the inspected
definitions. The added results below are independently kernel-checked.

Three levels must remain distinct:

1. The actual checker accepts no closed `Bot` program and no opposed pair.
   These are universal Lean theorems.
2. The machine accepts `E[Bot] : Box Bot -> Bot` and
   `H1 : Opposed -> Bot`. Literal package acceptance exactly matches the
   corresponding raw-checker conditions, with a metatheoretic logical reading.
3. An object-language arithmetic formula describing the checking algorithm,
   together with an internal proof of its universally quantified consistency,
   has not been implemented.

The currying theorems for `Certificate` and `OpposedWitness` establish an
external equivalence of propositions. They do not translate arbitrary Lean
functions or quantified formulas into the object language. The model is
therefore described as an executable analogue of self-justification with
specialized packages, rather than as a realization of all Willard machinery.
The absence of accepted inputs to the refuters is expected from consistency;
it is not itself a defect in a consistency proof.

There is also a difference behind the H0/H1 names. In this machine the
external H1 theorem follows from consistency and closure under application:
if `p : A` and `q : A -> Bot` are accepted, then `q p : Bot` is accepted.
`checker_h1` implements precisely that argument. The uniform package gives
one internal interface over runtime types; it is not evidence of a separate
increase in arithmetic proof strength. One must not transfer the comparison
between Willard's Level-0 and Level-1 consistency statements to these names
without translating the proof predicates and deduction methods.

## Primitive unquotation and the compilation contract

`E <p> -> p` releases an already represented program. Subsequent steps of the
machine execute it. There is no BCKI program implementing a syntax traversal
and interpreter here. The host function `run` supplies execution, just as the
host function `infer` supplies checking.

This terminology matters in the literature too: Brown and Palsberg distinguish
recovering a program from its representation from evaluating represented code
to a representation of its result. Their distinction is not an implementation
result for this machine. [Typed Self-Evaluation, section 1](https://web.cs.ucla.edu/~palsberg/paper/popl17-full.pdf).

The earlier proposed equation

```
C_check encode(p) encode(A) -->* encode(check(p,A))
```

is necessary but underspecified. Preprocessing could hide checking inside the
encoding. Bauer's analysis of typed self-interpreters illustrates the broader
problem that weak encoding conditions can admit misleadingly trivial
constructions. It does not establish a no-go theorem for our BCKI checker.
[On Self-Interpreters, introduction and section 3](https://math.andrej.com/wp-content/uploads/2016/01/self-interpreter-for-T.pdf).

A meaningful target for this project is now:

- Fix finite, faithful raw syntax representations for programs and types.
  Give a structural encoder and a decoding/round-trip specification. The
  encoder must not decide typing judgments, cache inferred types, embed
  acceptance answers, or normalize the represented program.
- Include every constructor of the language being checked, annotations and
  rejected syntax. Do not require a typing proof to construct a raw input.
- Produce one finite closed program using only B, C, K, I and application,
  with no host callback, remaining checker opcode, or bound-specific rebuild.
- Prove the exact Boolean execution equation for every raw input, including
  the encoded checker implementation. Account for its source representation
  and type acceptance; an algorithm compiled for a different language is not
  thereby self-hosting.
- If claiming preservation of the reflected calculus as a whole, additionally
  give a translation preserving the relevant typing and code operations.
  Checker compilation alone does not compile `E`, `seal`, or H1.
- Account for representation size, preprocessing, and checking work separately
  from BCKI reduction count. The present `nodes` measure even erases type
  annotation sizes, so it is not a bound on host checking cost or input bytes.

This is an explicit acceptance contract, not a completed compiler. Neither
normalization alone nor the present failure to supply a compiler proves its
impossibility under all representations.

## Checker typing and self-tests do not establish correctness

[RawReview.lean](../../code/affine-reflection/RawReview.lean) constructs both
constant-true and constant-false functions with exactly the declared checker
type `Raw -> TypeCode -> Bool`. The constant-true function:

- is accepted at that type by the real checker;
- returns true when asked to check itself at that type;
- also returns true for `junk` at `Bot`, which the real checker rejects.

`self_check_not_refines` proves all three properties for one concrete object
program. This is a counterexample to the sufficiency of self-testing, not a
counterexample to the actual checker's consistency. A Boolean claim that
junk is a proof is not a sealed proof of `Bot`.

## A precise condition for replacing a checker

Let `invoke c p A` execute candidate `c` on raw program `p` and type `A`.
The review defines the Lean proposition

```
Refines(c) := forall p,A,
  invoke(c,p,A) = true  ->  check(p,A) = true.
```

This one-way condition suffices to transfer the old checker's rejection of
`Bot` and opposed pairs. It also ensures that each candidate-accepted program
terminates at a value of its advertised type under the **existing** evaluator.
`refines_no_bot`, `refines_no_pair`, and `refines_run` prove these claims.

`Faithful(c)` additionally requires the correct Boolean result on all inputs.
The built-in checker is faithful. Rejecting everything satisfies `Refines`
but is not faithful, as the valid program `star : Unit` witnesses. Acceptance
soundness is therefore not enough to establish completeness, task success,
or improvement. Candidate type checking also remains relevant for a proper
Boolean interface, independently of this one-way guarantee.

These conditions are external Lean specifications. No object-language
certificate for them or agent adoption mechanism has been added. They justify
reuse of the existing evaluator, not arbitrary changes to reduction rules,
hardware, external effects, or the meanings assigned to types.

## A concrete consequence of the consistency theorem

The review proves for all raw inputs that:

```
run(seal[Bot] raw(p))                 = none
run(checkPair raw(p) raw(q) type(A))   = none.
```

It also constructs `constantPair`, an accepted program that discards its
three arguments using K and returns the existing `none Opposed` literal.
`constantPair_equivalent` proves exact equality of results with `checkPair`
at this raw-call interface. No checking algorithm is invoked by the constant
implementation. This is a concrete externally justified specialization that
removes checking work; no runtime speedup was measured, and the original
primitive remains unchanged. It is not a pure-BCKI implementation of general
checking, since it still uses an Option literal and solves only this uniformly
negative query. Nor is the theorem a claim that source quotations are equal.

This qualifies the earlier assessment that no agent benefit has been shown:
there is a proved program simplification, but no demonstrated agent benefit.
The simplification was justified by the external consistency proof, not by an
agent internally proving the transformation correct from H1.

## The duplication counterexample is now fully typed in Lean

[UnsafeTyping.lean](../../code/affine-reflection/UnsafeTyping.lean) defines a
separate relation that adds exactly W's usual type to the original core.
It proves that every state of `Decrease.lean`'s existing four-step infinite
cycle has type `Bot`. Previously only the reductions were kernel-checked;
the unsafe typing was supplied by Python tests. The safe machine continues
to reject W as executable code.

The counterexample combines W with this model's unquotation and negative
recursive type G. It does not show that contraction is incompatible with
every safe programming language. Likewise, termination of each closed run
does not prohibit an interactive agent composed of successive terminating
runs. The missing work is a specified interaction/resource model and its
preservation invariant, rather than an inference that all agents must loop
inside one closed term.

## Refined direction

Keep the current machine as a small verified baseline. The next self-hosting
step is to choose and validate a structural raw representation against the
contract above, then construct a checker or prove an obstruction for that
specific representation. Do not silently count primitive checking or
precomputed answers as compilation. Behavioral replacement conditions are
now precise, but bringing them into an agent's own logic requires further
language design and a new whole-language soundness argument.

The review adds no general self-hosting theorem, no internal arithmetic
consistency formula, and no proof of a useful self-improving agent.

## Evidence

The acceptance specifications were written before implementation and first
failed because the proof modules did not exist. An added self-acceptance
specification separately failed for the then-missing theorem.
[ReviewChecks.lean](../../code/affine-reflection/ReviewChecks.lean) contains
the acceptance suite; [validation-review-red.txt](../../code/affine-reflection/validation-review-red.txt)
preserves both failures. The final compilation, regression, and theorem
dependency results are in [validation-review.txt](../../code/affine-reflection/validation-review.txt).
All 16 review acceptance examples passed, along with the original 35 raw
examples, executable demo, and 11 Python regressions. The axiom audit covers
all 25 public theorems added in the two proof modules; dependencies are empty
or confined to `propext` and `Quot.sound`.
