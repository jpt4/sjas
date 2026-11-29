# ADR-0012 — Dual syntax representations in untyped BCKI

Date: 2026-11-29. Status: complete for the syntax-equality component;
full self-hosting remains unresolved.
Branch: `research/affine-dual-code`, based on `a8d64379`.

The active goal remains a concrete executable analogue of self-justification,
including the unresolved self-hosting question. ADR-0011 rules out the native
checker interface and uniform simple-type representations, but not all
untyped encodings. Investigate that remaining route rather than assume a
richer primitive checker is sufficient.

Represent a finite binary tree in two complementary ways. Its positive view
is a Scott constructor encoding. Its negative view is a structurally generated
pattern matcher for that tree. A pair contains both views. One fixed affine
term selects the negative view of one input and the positive view of the
other. Compile every constructor and the comparator into B, C, K, I.

The encoder must use fixed constructor programs and structural recursion only:
no comparison with the other operand, type inference, cached acceptance result,
normalization of the input, or hidden runtime primitive. The negative view is
executable matching code specialized to the represented syntax; this must be
disclosed and assessed against the self-hosting encoding contract, not called
ordinary passive raw data. It does not generate the full checker.

Acceptance gates for this component:

1. Execute a single fixed pure BCKI comparator on equal and unequal finite
   trees, including deep inputs and mismatches below the root. Show the target
   contains only the four combinators and application.
2. Give a faithful structural representation of all existing RawMachine type
   codes as binary trees, with a decoder/round-trip check. Exercise all type
   constructors, including Bot, G, Raw, TypeCode, Bool, Opposed, and Option.
3. Explain and prove the all-size comparison equations. Distinguish paper
   proofs, kernel-checked compiler lemmas, and runtime regression evidence.
4. Verify the affine bracket-abstraction step in Lean if feasible in this
   phase; do not claim that Python tests prove its general correctness.
5. Audit whether this is a genuine usable representation or shifts required
   work into preprocessing. Preserve the larger goal: type equality is only
   a component; raw-term inference, checking its own implementation, and H0/H1
   for a revised complete language remain required and uncompleted.

Write tests before implementation, record red/green evidence, keep the
existing safe machine unchanged, and record findings in LOG.md. Do not mark
the thread goal complete on the strength of this comparator.

## After-action report

All five component gates are met. A fixed 35-node pure BCKI comparator
compares arbitrary finite binary trees. Lean proves successful affine
bracket compilation simulates substitution, the all-size directed comparison
reductions, target purity, canonical encoder/decoder round-trip, and an
encoding bound of 144 times the number of binary nodes plus 51.

The serialization covers all ten constructors of the actual `RawMachine.Ty`,
with a verified partial inverse and exact comparison reduction theorem.
This is not a common-simple-type encoding and does not refute the previous
finite-model obstruction. The comparator trusts view agreement: a proved
counterexample shows mixed positive/negative views can mislead it. The
decoder is a left inverse on canonical inputs, not an agreement validator.

The encoder uses fixed programs and structural recursion, without typing,
normalizing, or knowing the other operand. Its negative view nevertheless
contains executable specialized matching code. Full raw-term inference has
not been compiled, and no checker answer is moved into this representation.
The future use of richer generated views must be assessed against the same
encoding contract. No old H0/H1 result is extended by this component.

Validation comprises 17 new and 57 existing Lean acceptance examples,
the dependency audit, and 20 Python tests. Tests began red. All added public
theorems exclude classical choice and sorry. Python/Lean refinement and
confluence are not formalized. See the
[research record](../../docs/log/2026-11-29-dual-syntax-bcki.md) and
[validation](../../code/affine-reflection/validation-dual.txt).
