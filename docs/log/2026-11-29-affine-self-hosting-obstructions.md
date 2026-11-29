# Can the affine machine self-host its checker?

Date: 2026-11-29. Baseline: `research/affine-reflection` at `6e4cb902`.

The new answer is a scoped impossibility result. There can be no pure BCKI
checker with the current typed interface. Replacing the raw data by encodings
at fixed simple types does not repair the problem, provided Boolean outputs
have their ordinary observable meaning. This does not rule out every untyped
or type-indexed encoding, nor does it rule out self-hosting in a richer
language. The safe machine itself is unchanged.

## 1. The literal interface is impossible

The present interface is

```
Raw -> TypeCode -> Bool.
```

These are distinct primitive types. A term made exclusively from the existing
annotated B, C, K, I and application cannot inhabit that type. Interpret Raw
and TypeCode as true propositions, Bool as false, and arrows as implication.
Every typing instance of BCKI is valid in this interpretation, and application
preserves validity. The proposed checker type would then assert
`True -> True -> False`, which is false.

`SelfHosting.no_pure_checker` proves this result against the actual
`RawMachine.Typed` relation. This elementary obstruction includes the fact
that pure BCKI has no primitive Bool constructor. Encoding Booleans as
functions changes the interface and therefore requires the next argument.

## 2. The actual checker distinguishes infinitely many type codes

For all finite types A and B, the implemented checker satisfies

```
check (none A) (Option B) = decide(A = B).
```

The program `none A` is an empty Option value carrying an annotation A; its
inferred type is `Option A`. Thus a correct checker must distinguish, for
example, `Option Unit` from `Option (Option Unit)`, and so on without a fixed
bound. This is a concrete requirement of the existing checker, independent
of self-reference or the consistency principles.

Define `tower 0 = Unit` and `tower (n+1) = Option (tower n)`. The review proves
that the tower types are pairwise distinct. It then proves:

> For every natural n, every map `encode : Ty -> Fin n`, and every function
> `classify : Term -> Fin n -> Bool`, it is impossible that
> `classify p (encode A) = check p A` for all raw p and all types A.

The program argument of `classify` is deliberately unrestricted; only the
target type passes through a finite abstraction. A collision between the
encodings of `Option (tower i)` and `Option (tower j)` makes `classify` return
the same answer for the fixed program `none (tower i)`. The actual checker
returns true for the first query and false for the second when i differs
from j.

The finite collision argument is constructive. Its Lean proof assumes an
injective bounded map from naturals, removes the value at zero, compresses
the remaining range, and recurses on the finite bound. No excluded middle
or classical choice is used.

The exact theorem is `SelfHosting.no_finite_typecode` in
[SelfHosting.lean](../../code/affine-reflection/SelfHosting.lean).

## 3. Application to uniform simply typed BCKI

Consider this explicit compilation contract:

- Every raw source program p has a closed pure BCKI encoding at one fixed
  simple type R, including ill-typed source programs.
- Every source type A has a closed pure BCKI encoding at one fixed simple
  type T. R and T are finite simple types built from atoms and arrows.
- A fixed closed BCKI term has type `R -> T -> BoolRep`.
- Its result on each encoded input reduces to the correct Boolean encoding.
  Use ordinary Church Booleans, or require a typed observer distinguishing
  the two outputs in the finite interpretation below.

This contract is impossible, by the following paper argument applying the
Lean-checked finite-factorization theorem.

Interpret each target atomic type by a two-element set, and each arrow type
by the full function set between its interpretations. Induction on simple
types gives a finite interpretation at every type:

```
card(atom) = 2
card(A -> B) = card(B) ^ card(A).
```

B, C, K and I have their usual function interpretations; every reduction
preserves the interpretation. Church true and false have different
interpretations, since they select different arguments. This is the standard
finite set semantics of the simply typed lambda calculus, of which typed
BCKI is a fragment. A primary account of the finite set interpretation and
its operational soundness appears in
[Valiron and Zdancewic, section 3](https://arxiv.org/pdf/1406.1310).

Let n be the cardinality of the interpretation of T. The semantic value of
each encoded type is an element of that finite set, which can be numbered by
`Fin n`. For each raw p, the interpreted checker applied to its encoding is
a function on those finite type values. Observing its Boolean output gives
a `classify` function exactly of the forbidden form in section 2. Correct
reduction to true/false would contradict `no_finite_typecode`.

This is not an assumption that programs occupy bounded memory or have bounded
syntax size. There are infinitely many syntactic BCKI terms. The point is that
terms at a fixed simple type have finitely many meanings in this sound model,
and a typed program cannot distinguish equal meanings into different Boolean
answers. One such sound model suffices for the contradiction.

The argument already concerns ordinary type checking. No self-reference,
consistency axiom, or incompleteness theorem is used. The same finite-model
obstruction applies to pure simply typed lambda calculus with duplication;
it is a limitation of the uniform simple-type representation, not merely
the absence of W.

**Formalization boundary:** the native-interface theorem, exact checker
equation, distinct tower family, and general finite-factorization obstruction
are kernel-checked. The construction of the standard finite set model and its
application to an encoded BCKI compiler are a mathematical proof given above;
this review does not mechanize an entire target compiler calculus and model.

The argument needs observable Boolean outputs. It does not silently assume
that an arbitrary external decoder inspecting syntax respects this semantic
model. Such a decoder would be another operation requiring implementation.

## 4. What is still open

Pure BCKI terms are individually simply typable, but that fact does not imply
that an infinite family of raw-data encodings shares one fixed representation
type. Hindley's result concerns individual typability; using it to infer the
uniform premise above would be invalid.
[BCK-combinators and linear lambda-terms have types](https://www.sciencedirect.com/science/article/pii/030439758990100X).

Consequently, this is **not** a proof that every pure untyped BCKI encoding of
the checker is impossible. A proposal allowing the representation type to
vary with the represented input, or abandoning the typed interface, must be
examined separately. It still must satisfy the previous review's honesty
conditions on encodings and include the checker's own implementation. No such
construction is supplied here. Bauer's discussion of typed representation
families is relevant context, not a positive construction for this checker.
[On Self-Interpreters](https://math.andrej.com/wp-content/uploads/2016/01/self-interpreter-for-T.pdf).

These are the resulting choices:

| Requirement retained | Consequence |
| --- | --- |
| Current primitive Raw/TypeCode/Bool interface, pure BCKI body | Impossible: native-interface theorem |
| Uniform encodings at fixed simple types, pure BCKI, observable Booleans | Impossible: finite-model argument |
| Pure untyped BCKI with nonuniform typing of representations | Not settled here; no construction established |
| Uniform raw syntax plus richer inductive data and recursion | Outside this obstruction; requires a new language and metatheory |
| A fixed finite input bound | Outside the infinite-family obstruction, but not the all-input checker requested |

The checker algorithm itself is a terminating structural walk; the issue is
expressibility in the target basis and interface, not uncomputability of
checking. Inductive raw data with controlled structural recursion is a
possible research direction for expressing it as ordinary source code.
However, adding that facility to this reflected calculus is not justified by
its totality in isolation. Its interactions with E, seal, code construction,
and resource reuse need a new whole-language argument. The existing W cycle
already shows why unrestricted duplication cannot simply be restored.

For an agent, this strengthens the earlier assessment: the uniform typed
route to editing and checking the verifier cannot be completed by filling in
a BCKI compiler. One must change the representation/typing contract or the
computational basis. Neither alternative has yet been shown to preserve the
desired reflection properties or produce a useful self-improving agent.

## Validation

Acceptance specifications preceded implementation; their missing-module
failure is retained in
[validation-self-hosting-red.txt](../../code/affine-reflection/validation-self-hosting-red.txt).
An initial proof of tower injectivity acquired classical choice through
simplification; explicit constructor cases removed it. The six acceptance
checks and six public theorem dependency reports are in
[SelfHostingChecks.lean](../../code/affine-reflection/SelfHostingChecks.lean).
The final build and regression results are recorded in
[validation-self-hosting.txt](../../code/affine-reflection/validation-self-hosting.txt).
All six new examples and the 51 examples in the two existing Lean check suites
passed with warnings treated as errors. All six new theorem dependencies are
confined to `propext`/`Quot.sound` or none. The safe definitions are unchanged.
