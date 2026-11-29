# Affine reflection, self-hosting, Willard, and self-improvement

Source audit: `research/affine-reflection` at `3185da01`, 2026-11-28.
This is an assessment of the implemented model, not a new implementation or
a claim that the remaining compilation problem has been solved.

The subsequent [design review](2026-11-28-affine-reflection-design-review.md)
adds formal counterexamples and refinement theorems. It also tightens the
encoding criterion below and clarifies primitive unquotation versus a
source-implemented interpreter.

The [next review](2026-11-29-affine-self-hosting-obstructions.md) establishes
obstructions for the current typed interface and uniform encodings at fixed
simple types. Its conclusions go beyond the absence of an implementation
reported here, but do not rule out every untyped encoding.

## Finding

The machine is **not self-hosting under the requested criterion that its
checker compile to pure BCKI**. It has an executable primitive checker,
implemented in Lean, and a whole-machine consistency proof covering that
primitive. Those are distinct accomplishments.

The earlier completion claim was explicitly scoped to the extended machine
with primitive checking and specialized evidence packages. It does not
establish the stronger pure-BCKI objective. Describing the result merely as
"BCKI with a self-hosted checker" would be incorrect.

## What the implementation contains

In [RawMachine.lean](../../code/affine-reflection/RawMachine.lean):

- Lines 20–35 declare the instruction set, including `check`, `seal`,
  quotation operations, and the uniform `h1` instruction.
- Lines 51–69 give their types. In particular, `check` is assigned
  `Raw -> TypeCode -> Bool` by the primitive type table.
- Lines 73–89 implement structural inference and Boolean checking in Lean.
- Lines 150–155 define checking and sealing reductions by calling that
  Lean algorithm. A call counts as one machine macro-step.
- Lines 489–509 establish H0/H1 for the actual Boolean checker and the
  entire instruction set, not just the original BCKI fragment.
- Lines 511–537 establish the internal refuters and exact acceptance
  equations for their certificate packages. Lines 611–630 give the
  universal logical readings in Lean.

The self-check demo asks the type table for the type of the `check`
instruction. A further demo checks and seals that instruction and invokes
it. These exercise the primitive interface; they do not traverse a BCKI
implementation of the checking algorithm. The arbitrary-input execution
theorem is useful, but it likewise connects the instruction to the host
algorithm rather than eliminating it.

The original Python bracket abstraction translates affine variable binding
into BCKI while retaining existing constants. Its presence is not a compiler
for Lean structural recursion, raw syntax inspection, or type equality.

For the requested result we would need a fixed closed BCKI term `C` and
explicit input/output representations satisfying, for every raw program
`p` and type code `A`,

```
C encode(p) encode(A)  -->*  encode(check(p,A)).
```

That must include malformed inputs and the language containing the checker
itself. The term cannot call `check`, `E`, or another host algorithm as a
remaining primitive. A self-hosting claim also needs to account for how the
checker is represented and accepted in its own source language. The
representation and typing/reflection theorems must cover that implementation.

The equation alone is insufficient without constraints on `encode`: an
encoder must not perform the checking work or insert its answer into the
input representation. The review requires a fixed faithful structural
encoding of raw syntax, independent of `infer`, with explicit treatment of
invalid inputs and type annotations. Checking a represented instruction is
also separate from implementing the represented algorithm.

No such compiler, term, or simulation proof exists here. This audit does not
prove impossibility for every possible BCKI data encoding. Pure BCKI's
nonduplication and normalization make the compilation obligation substantive;
they do not, by themselves, prove that a Boolean checker cannot be encoded.
Bounded unrolling or supplying a fresh specialized checker for each input
bound would not establish the stated single-checker result.

## Comparison with Willard

A proof checker decides whether a supplied finite proof is valid; it does
not decide whether every proposed statement has some proof. A consistency
statement says that no valid proof of contradiction exists. A self-hosted
checker is an implementation property: checking code is written in, or
compiled into, the language it checks. These properties should not be
identified.

Willard defines self-justification using two conditions: a theory asserts
its own consistency for its specified deduction method, and it actually
is consistent. His Type-A examples permit total addition with tableaux;
some Type-NS examples instead support Hilbert deduction. Thus one should
not summarize all SJAS as lacking total successor or addition.
[Willard 2011, introduction](https://arxiv.org/pdf/1108.6330).

Willard's 2001 construction explicitly arithmetizes its proof relation.
`IS(A)`'s Group-3 axiom excludes its own tableaux proofs of `0=1`;
Appendices B–D construct the relevant encodings, including the
self-reference. This is internal mathematical description of checking,
not a BCKI compiler or a programming-language bootstrap.
[Willard 2001, section 2 and Appendices B–D](../../nachlass/papers/willard2001_self_verifying_axiom_systems_author_jsl1.pdf).

The later Level-1 formulation excludes proofs of both a designated
arithmetic sentence and its negation. Its consistency-preservation theorem
has hypotheses about the input theory and deduction method. Willard also
distinguishes this from unrestricted reflection, giving more limited
reflection results instead.
[Willard 2013/2014, sections 4 and 9](https://arxiv.org/pdf/1307.0150).

The present machine realizes the analogous negative statements using
`Box Bot -> Bot` and `Opposed -> Bot`. `Opposed` packages a runtime type
`A` and accepted programs at `A` and `A -> Bot`. Exact package acceptance
is proved for the actual checker. However, arbitrary arithmetic predicates,
dependent quantification, and internal formulas describing the checker
algorithm are absent. The universally quantified Boolean-checker theorems
are Lean metatheorems. The internal terms are refuters of the specialized
packages. This is an executable analogue with an explicit interpretation,
not an implementation of Willard's arithmetic theory.

The mechanisms differ too. Our reduction rules never duplicate an input
program and strictly decrease expanded term size. Willard's arithmetic
systems do not impose that BCKI restriction. Comparing their arithmetic
strength with our typed reflection requires a translation that has not
been constructed; neither a blanket equivalence nor an overall ordering
of logical strength has been established.

Consequently, the missing compiler is a real deficiency against the user's
requested computational criterion. It is not a property that Willard's
papers supply merely by establishing self-justification. Willard does
supply a developed internal language for proof predicates and arithmetic
that this prototype lacks. Neither an internal consistency declaration nor
self-hosting removes the need for a metatheoretic correctness argument.

## Consequences for a self-improving agent

**Changing programs while keeping the checker fixed.** The model can check,
seal, and execute received code. This provides a concrete checked-code
interface. Turning it into an agent still requires specifications for state,
actions, observations, goals, and the safety property carried by a type.
Type correctness in this prototype alone says nothing about achieving an
external goal. An ordinary fixed verifier can support program replacement
without a self-consistency axiom; no comparative agent benefit has been shown.

**Optimizing or replacing the checker.** Currently the implementation of
`infer` is outside the object program. Replacing a quoted `check` instruction
does not replace that implementation. Pure-BCKI compilation could make the
algorithm available as ordinary object code, but accepting its function type
would not prove that it returns the right answers: an always-true checker
has the same input/output shape. A replacement needs a behavioral theorem,
such as exact acceptance equivalence with the old checker, or a proved
safety-preserving relation. Our language has no developed internal language
for stating and proving that replacement obligation.

The review now formalizes one sufficient condition in Lean: every acceptance
by the candidate implies acceptance at the same type by the existing checker.
This transfers H0/H1 and the existing evaluator's guarantees. It permits a
more conservative checker, so it does not ensure completeness or improvement.
Changing the evaluator or primitive rules would require a further proof.

**Strengthening reasoning.** A consistency statement for the current theory
does not automatically justify additional axioms, a stronger successor
checker, or the truth of every accepted proposition. Separate reflection,
interpretation, or safety arguments are needed. Self-hosting makes code
available for modification; it does not provide those arguments.

**Continuing indefinitely.** Every closed run of this machine terminates by
strict syntax-size descent. A long-lived agent could use successive finite
runs, but fresh input/resources, retained state, and the handover invariant
would then be additional semantics to specify and verify. The current model
does not establish an indefinitely continuing lineage. Simply restoring
unrestricted duplication is not a valid repair: the original reflected core
has a checked four-step loop at `Bot` when `W` is added.

The review has now kernel-checked the type of every state in that loop as
well as its reductions. This counterexample relies on the existing reflected
negative recursive type; it is not a claim that duplication is unsafe in
every typed language.

Yudkowsky and Herreshoff discuss a related resource-descent problem for a
Willard-style route in section 4.2, while treating a possible observed-resource
repair as a suggestion, not a completed adaptation. Their section 5.3 also
distinguishes a fixed internal approval criterion from a unified account of
the consequences of modifying the agent or its hardware. These are useful
research distinctions; neither paper nor our prototype establishes a useful
general self-improving agent.
[Tiling Agents, sections 4.2 and 5.3](https://intelligence.org/files/TilingAgentsDraft.pdf).

The strongest established result remains a concrete, terminating affine
reflection machine whose actual primitive checker is covered by its
consistency proof. Pure-BCKI self-hosting, verified checker replacement,
and a demonstrated benefit to an improving agent remain separate open tasks.

## Validation of this assessment

Read the current checker, primitive reductions, whole-checker theorems,
representation equations, abstraction helper, and prior validation record.
Checked the comparison against the primary papers linked above and the
repository's source extractions. This change is documentation only; no new
calculus, compiler, theorem, or runtime experiment is claimed.
