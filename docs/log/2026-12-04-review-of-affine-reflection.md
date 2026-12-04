# Review of the affine reflection machine

Date: 2026-12-04. Reviewer: Claude (Opus 5.5), at the user's request.
Work reviewed: the Codex session with model gpt-6-astra ("Astra"),
2026-11-27 to 2026-11-29. Its goal, as the user set it, was to "take a fresh
approach to the question of a computational model with the executable
analogue of self-justification", ideally "a combinator calculus, automaton,
or other extremely concrete model".

## Extent of the review

**Read in full:**
- ADR-0011, ADR-0012, and the uncommitted draft of ADR-0013;
- the six notes dated 2026-11-27 to 2026-11-29;
- the README;
- the definitions in `RawMachine.lean` (syntax, type table, checker) and the
  statements of its main theorems.

**Not read line by line:** the remaining proof scripts. Their kernel checks
stand in for that reading.

The branches are:
- `research/affine-reflection`, at `a8d64379`;
- `research/affine-dual-code`, at `f3e87f01`, which contains the former;
- `research/affine-clocked-checker`, also at `f3e87f01`. Its ADR-0013 work
  is uncommitted and lives in its worktree.

## Reproduction

The checks were rerun from a clean `git archive` of `f3e87f01` with Lean
4.32.1, with warnings treated as errors.

- All nine modules build.
- All six check suites pass.
- The demo runs.
- The 20 Python tests pass.
- Of the 45 axiom reports, none lists `Classical.choice`, `sorryAx` or a
  native-decide axiom.

This review adds [`GodelCheck.lean`](../../code/affine-reflection/GodelCheck.lean),
which depends only on `propext` and `Quot.sound`. It proves two results:
- `no_godel`: no accepted closed program has the Gödel type `G`;
- `no_godel_refutation`: none has type `Box G -o Bot`.

Both follow from the existing `consistency` theorem.

## Verdict

The machine is a sound, honestly scoped and fully verified model of *how*
self-justification is possible: one combinator separates consistency from
inconsistency. It is not a model of a self-justifying system that can
compute anything worth justifying. Its price for self-trust is to forbid all
copying, everywhere. Every run takes fewer steps than its term has nodes.

Every later attempt to extend the machine, both the dual-syntax comparator
and the clocked checker, gets its extra power the same way: the input brings
the work with it. That idea is the λᶜᵉʳᵗ certificate design, and the
"size with income" guard of ADR-0010. The open question that matters is that
income model, not a BCKI compiler.

## What the machine establishes

**The machine.** It has:
- the affine combinators B, C, K and I, which can rearrange and discard
  arguments but never copy them;
- primitive unquotation `E : Box A -o A`;
- quotation of code (`D`) and application of code (`M`);
- a Gödel type `G ≅ Box G -o Bot`, with explicit fold and unfold maps (`F`, `U`).

Every reduction strictly shrinks the term. Within Lean's kernel, the machine
accepts no closed term of type `Bot`.

**H0 and H1.** It also accepts:
- `H0 = E[Bot] : Box Bot -o Bot`;
- a single `H1 : Opposed -o Bot`, uniform over runtime type codes.

Both are stated for the machine's own checker. The checker covers its own
instruction, `seal`, and H1.

**Adding copying breaks it.** Adding only `W f x -> f x x` yields a closed term
of type `Bot` that cycles in exactly four steps. Lean checks both the cycle
and the typing of every state in it.

**How this bears on G2.** Here `□` is read as `Box`.

- The machine accepts `¬□⊥`, but `GodelCheck.lean` shows it accepts neither
  `G` nor `¬□G`.
- In PA, `G ↔ ¬□⊥` is provable. Its hard direction passes through `□G → □⊥`.
  That step uses one unknown proof of `G` twice: once to obtain `□□G`, and
  once to unfold it to `□¬□G`.
- In the machine, a *closed* proof may be written twice in the source. That
  is how `no_godel` is proved.
- An *unknown* proof cannot be used twice without `W`.

This is the contraction diagnosis of Beklemishev and Shamkanov, made
executable. It is also the "copy uniformly" leg of the
[2026-11-20 note on cost and G2](2026-11-20-cost-and-g2.md) (on branch
`tiler`). The machine composes evidence uniformly (`M`) and verifies it
uniformly (`D`), but cannot copy it. That is exactly why `H0` survives.

**Astra's self-limiting claims are accurate.** The notes say plainly that:
- `E` and the checker are host primitives;
- the H0/H1 readings are Lean metatheorems;
- the machine does not self-host.

I found no overclaim in the final notes.

## Limits, issue by issue

1. **Novelty.** The underlying phenomenon is old: naive self-reference is
   consistent once contraction is removed. Grishin (1974) showed this for
   naive comprehension in contraction-free logic; Terui's light affine set
   theory (2004) is a later instance. Neither is cited; I name them from
   memory and did not read them for this review. Beklemishev–Shamkanov and
   Gross et al. are cited, and Astra disclaims novelty for the
   proof-theoretic motivation. The contribution is concreteness: a
   ten-constant machine with kernel-checked metatheory.

2. **The price.** Ordinary functions cannot copy either, so the machine has
   no iteration and no recursion. A run takes fewer steps than its term has
   nodes, the input included. Any work beyond that must arrive inside the
   input as code. The notes say only that it "loses much more ordinary
   programming power". They never measure what remains.

   The comparison with Willard decides the matter. His Type-A systems prove
   addition total and reason about a real arithmetic, while this machine
   justifies a language too weak to need justification. For the essay's aim
   of a buildable self-justifying machine, this is the deciding limitation.

3. **A thin self.** H0 is the reflection opcode itself. Its soundness is
   Lean's theorem about the host's `infer` and `run`. The fair analogue is
   Willard's Group-3 axiom, which asserts consistency outright and is safe
   because the base theory is weak. It is not Willard's arithmetized proof
   predicate. The 2026-11-28 comparison note makes this point itself.

4. **The self-hosting obstructions are correct but shallow.**
   - `no_pure_checker` reads the atoms `Raw` and `TypeCode` as true and
     `Bool` as false. It therefore depends on `Bool` being an atom.
   - The finite-model argument is the standard fact that simply typed
     λ-terms at a fixed type cannot decide equality of unbounded data.
   - As Astra notes, neither result involves self-reference.

5. **The dual-syntax result is prepaid work.** Each encoded node carries its
   own copy of fixed matching code, so the input supplies the copies the
   comparator may not make. `mixed_accepts` shows what that costs: a pair
   whose two views disagree is trusted anyway. Catching such a pair means
   comparing the two views, and comparing needs a copy or more prepaid work.

   So the self-hosting question here is the same question as in λᶜᵉʳᵗ: who
   pays for copies, and who checks the payment. The notes do not draw this
   connection.

6. **ADR-0013 (the clocked checker) is unfinished.**
   - The session ended on 2026-11-29 at 20:27 UTC, partway through
     "running that same program through the BCKI backend".
   - What exists is Python only: `clocked_vm.py`, `compiled_checker.py`,
     `bcki_runtime.py` and their tests, plus one green probe of the
     compiled checker. None of it is committed, pushed or logged.
   - Its clock is a bound supplied with the input: more income. The ADR's
     own warning against counting a "fuelled approximation" as completion
     applies.

7. **Process.**
   - **Tools.** The work uses Lean and Python. The user asked on 2026-11-13
     that machine checks use Ansatz and Clojure, though Astra may not have
     had that instruction. As a result, none of these proofs connects to
     λᶜᵉʳᵗ's Ansatz development.
   - **What was done well:**
     - ADRs preceded the work, and red runs are recorded;
     - the axiom audits are real;
     - coverage gaps are documented.
   - **Placement.** The Log entries live only on the research branches.

## What would decide whether this line is worth continuing

The question is what the machine can compute once inputs may carry income,
such as tokens or a clock, while `H0` and `H1` still hold for the extended
checker. That is λᶜᵉʳᵗ's design question, asked in its smallest setting. It
would be best answered in Ansatz, alongside λᶜᵉʳᵗ. A pure-BCKI compiler for
the current checker would not answer it.
