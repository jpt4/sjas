# Unbounded syntax equality in pure BCKI

The full machine is still not self-hosting. This continuation establishes a
positive result within the remaining untyped route: **one fixed closed BCKI
program compares arbitrary finite syntax trees, and consequently every type
code of the actual raw-code machine**. Lean verifies the compiler, directed
reduction theorem, faithful encoding, and a linear representation bound.
There is no new checker, reflection rule, or whole-language H0/H1 theorem.

Worktree: `research/affine-dual-code`, based on `a8d64379`.
Decision: [ADR-0012](../../nachlass/refinement/ADR-0012-dual-syntax.md).

## Starting from the prerequisites

A combinator program is a finite tree. Its leaves name instructions; an
application node supplies one program as another program's argument. BCKI
has exactly four instructions, with application associated to the left:

```text
I x       -> x
K x y     -> x
B f g x   -> f (g x)
C f x y   -> f y x
```

These rules rearrange or erase supplied subtrees. None copies an unknown
argument. Each contraction strictly decreases the number of tree nodes, so
every finite program terminates. This does not mean it cannot process large
inputs: an input can contain arbitrarily much finite syntax and executable
structure. It does mean that the representation of an input matters.

Lambda notation below is construction-time shorthand: `λx.body` means a
function supplying `x` to `body`. Each bound variable occurs at most once.
An affine bracket compiler eliminates these variables into B, C, K, I.
[Bcki.lean](../../code/affine-reflection/Bcki.lean) proves that every successful
compilation implements substitution by finite directed BCKI reductions,
under arbitrary instantiations of the remaining variables. It rejects an
attempt to use one variable on both sides of an application.

A Boolean is also a program. `true = K` selects its first argument;
`false = K I` selects its second. We use
`and = λp q. p q false` and `pair = λp n k. k p n`.

## The two views of a tree

Use binary trees with two different leaves, `false` and `true`. The positive
view is a constructor that selects one of three handlers:

```text
P(false)    = λf t n. f
P(true)     = λf t n. t
P(node l r) = λf t n. n (P(l)) (P(r))
```

The negative view is a pattern matcher specialized to that tree:

```text
N(false)    = λx. x true false (λp q. false)
N(true)     = λx. x false true (λp q. false)
N(node l r) = λx. x false false
                  (λp q. and (N(l) p) (N(r) q))
```

The implementation compiles fixed constructor programs once. For example,
`N(node l r)` is assembled by applying one fixed `NEG_NODE` program to
`N(l)` and `N(r)`. The encoder does not perform comparison, inference,
normalization, or a query about the second operand.

Store both views as `D(t) = pair (P(t)) (N(t))`. The comparator is fixed:

```text
equal = λa b. a (λp n. b (λq m. n q))
```

It takes the negative view of its first input and the positive view of its
second. Their structural interaction performs the comparison. No runtime
opcode beyond BCKI remains. The comparator occupies 35 tree nodes.

Its actual compiled target, with every application parenthesized, is:

```text
((C ((B B) I)) ((B K) ((C ((B B) I)) ((B (B K)) ((C ((B B) I)) I)))))
```

The negative view is **executable matching code**, not passive data. The
construction puts a copy of each fixed matching constructor at each input
node. That is where the repeated comparison work comes from despite the
absence of a copying instruction. It generates no full type checker and
precomputes no equality answer. This distinction must remain visible when
assessing the earlier self-hosting encoding contract.

## What is proved

[DualSyntax.lean](../../code/affine-reflection/DualSyntax.lean) proves, for all
finite trees `s,t`, the directed reduction statements

```text
N(s) P(t)             ->* answer(s = t)
equal D(s) D(t)       ->* answer(s = t)
```

Here `->*` is a finite sequence of the four rules in arbitrary application
contexts, including zero steps. The proof follows the first tree's structure.
Different root constructors immediately return false. Matching nodes compare
their corresponding children and combine the answers. `same_iff` relates
the structurally computed Boolean specification to actual tree equality.

The file also proves that every canonical encoding is closed pure BCKI and
that a syntax decoder recovers its tree. The decoder inspects the unreduced
positive constructor representation; it is a metatheoretic function, not an
instruction used by `equal`. If `m` is the number of binary nodes, then

```text
nodes(D(t)) <= 144 m + 51.
```

This counts every occurrence, including both views and repeated constant
programs. There is no bound-specific recompilation or hidden exponentially
large padding. Encoding time is linear in the input tree in the structural
cost model. Host allocation, recursion limits, and traversal overhead are
separate from the object reduction count.

[DualTypes.lean](../../code/affine-reflection/DualTypes.lean) imports the
**actual** `RawMachine.Ty`. It gives all ten constructors distinct finite
binary tags and recursive payloads, proves decoder/encoder round-trip and
injectivity, then proves

```text
equal D(typeTree A) D(typeTree B) ->* answer(A = B)
```

for arbitrary actual types. This includes Bot, Unit, G, Raw, TypeCode, Bool,
Opposed, arrow, box, and option. No bounded type universe is substituted.

The operational theorem establishes a directed reduction to the specified
Boolean. This phase does not mechanize BCKI confluence or a refinement proof
from Python's particular normalization strategy to Lean. Python execution
is independently tested; those tests do not replace the all-size theorem.

## Why this does not contradict the preceding obstruction

The preceding finite-model argument assumed one fixed simple representation
type for every input in each argument position. This construction makes no
such assertion. The size-dependent matching structure changes the typing
constraints of its encodings. Individual BCKI terms being typable does not
supply a shared simple interface for the whole family.

The native `Raw -> TypeCode -> Bool` impossibility result remains intact.
This comparator runs in untyped BCKI over encoded inputs; it does not inhabit
that native interface or replace the primitive raw checker.

## A concrete limitation: inconsistent views

The program cannot assume that every arbitrary BCKI pair is a canonical
encoding. Consider `pair (P(false)) (N(true))`. Its positive view says false,
but comparing it against `D(true)` returns true. `mixed_accepts` proves this
behavior, and a runtime regression exercises it.

The decoder intentionally recovers only the positive view. Successful
decoding alone therefore does not validate the negative view. The equality
theorem requires canonical encodings or another invariant strong enough to
establish that both views agree. A future internal constructor interface,
compiler, or adoption protocol must preserve that invariant. A self-improving
agent cannot treat arbitrary generated pairs as valid syntax evidence.

## What remains for self-hosting

Type equality is only one operation needed by the actual checker. We still
need one fixed BCKI program for the whole `infer`/`check` algorithm, structural
raw-term encoding covering every accepted and rejected constructor, and the
exact checking equation for every input. Its own implementation must be among
those inputs, with a precise source representation and typing account.

The next research question is how raw application checking obtains and uses
inferred types without runtime copying or putting inferred types/checking
answers into the encoder. Repeating fixed constructor code as a representation
technique does not by itself solve that question. Merely moving the full
checker into a specially generated negative view would require a fresh audit
against the encoding contract, not a declaration of self-hosting.

Preserving the reflected system additionally requires translations for its
code operations and whole-language H0/H1 validation. The old proofs remain
true for the unchanged old machine; they do not certify these future changes.
This result establishes no agent improvement, verified checker replacement,
or equivalence to Willard's arithmetic self-justification.

## Validation and evidence boundaries

Failing acceptance specifications preceded the compiler, comparator,
serialization, size bound, and canonical decoder implementations. The final
record is [validation-dual.txt](../../code/affine-reflection/validation-dual.txt).
It includes 17 new Lean acceptance examples, the 57 existing examples, and
all added public theorem dependency checks. Dependencies exclude
`Classical.choice` and `sorryAx`; the permitted dependencies are `propext`
and `Quot.sound`. An early simplifier-selected Nat order instance introduced
choice; retaining the explicit Boolean equality removed that dependency.

Twenty Python tests pass, including the eleven existing tests. The new tests
exercise all 484 ordered pairs of the 22 binary trees with at most two
internal nodes, deep equal/mismatched trees, all ten type constructors,
100 type pairs, purity, malformed representations, round-trip decoding,
and inconsistent views. A depth-24 equal comparison uses 6,955 initial BCKI
nodes and 1,461 contractions; this is an example, not a performance theorem.

Python's standard-library trace reports 99% line coverage of `dual_syntax.py`;
the only uncovered executable line is the size-bound violation assertion.
Coverage is not total: arbitrary malformed Python objects, all branch
combinations, and host recursion exhaustion are outside these tests.
The generic compiler is verified in Lean, but no cross-language
refinement theorem identifies the Python implementation with it. No changes
were made to the original raw machine, its primitive checker, or its proofs.
