/-
Review lemmas for ADR-0011. This file does not change the instruction set,
checker, or evaluator. Replacement conditions here are Lean propositions;
they are not new propositions or certificates inside the object language.
-/
import RawMachine
namespace RawReflection.Review

def checkerTy : Ty := .arr .raw (.arr .typeCode .bool)

/-- Execute a candidate through the same raw-input interface as `check`. -/
def invoke (c p : Term) (a : Ty) : Term :=
  run (.app (.app c (.raw p)) (.type a))

/-- One-way acceptance refinement is sufficient to reuse the existing
    evaluator's guarantees. It does not require accepting every valid input. -/
def Refines (c : Term) : Prop :=
  ∀ p a, invoke c p a = .tt → check p a = true

/-- Exact checking additionally requires the correct answer on every input. -/
def Faithful (c : Term) : Prop :=
  ∀ p a, invoke c p a = (if check p a then .tt else .ff)

/-- A checker-shaped program can ignore both inputs. K discards arguments;
    the Boolean literal remains an existing data primitive, not pure BCKI. -/
def constantChecker (b : Bool) : Term :=
  .app (.atom (.k (.arr .typeCode .bool) .raw))
    (.app (.atom (.k .bool .typeCode)) (if b then .tt else .ff))

theorem constantChecker_typed (b : Bool) :
    check (constantChecker b) checkerTy = true := by
  cases b <;> rfl

theorem constantChecker_exec (b : Bool) (p : Term) (a : Ty) :
    invoke (constantChecker b) p a = (if b then .tt else .ff) := by
  cases b <;> simp [invoke, constantChecker, run, step, contract]

theorem builtin_faithful : Faithful (.atom .check) := check_exec

theorem faithful_refines (h : Faithful c) : Refines c := by
  intro p a hp
  have hm : (if check p a then Term.tt else .ff) = .tt := (h p a).symm.trans hp
  cases hc : check p a <;> simp_all

theorem acceptAll_not_refines : ¬ Refines (constantChecker true) := by
  intro h
  have bad := h (.junk 0) .bot (constantChecker_exec true _ _)
  simp [check, infer] at bad

/-- Function type correctness alone is not a verifier correctness theorem. -/
theorem typed_checker_not_refines :
    ∃ c, check c checkerTy = true ∧ ¬ Refines c :=
  ⟨constantChecker true, constantChecker_typed true, acceptAll_not_refines⟩

/-- Even type checking the candidate and running its own self-acceptance
    test together fail to establish that it checks other inputs correctly. -/
theorem self_check_not_refines :
    ∃ c, check c checkerTy = true ∧ invoke c c checkerTy = .tt ∧ ¬ Refines c :=
  ⟨constantChecker true, constantChecker_typed true,
    constantChecker_exec true _ _, acceptAll_not_refines⟩

theorem rejectAll_refines : Refines (constantChecker false) := by
  intro p a hp
  rw [constantChecker_exec] at hp
  contradiction

theorem rejectAll_not_faithful : ¬ Faithful (constantChecker false) := by
  intro h
  have bad := h (.atom .star) .unit
  rw [constantChecker_exec] at bad
  simp [check, infer, opType] at bad

theorem refines_no_bot (h : Refines c) (p : Term) : invoke c p .bot ≠ .tt := by
  intro hp
  have bad := h p .bot hp
  rw [checker_h0] at bad
  contradiction

theorem refines_no_pair (h : Refines c) (a : Ty) (p q : Term) :
    ¬ (invoke c p a = .tt ∧ invoke c q (.arr a .bot) = .tt) := by
  intro hpq
  have bad := checker_h1 a p q
  rw [h p a hpq.1, h q (.arr a .bot) hpq.2] at bad
  contradiction

/-- The old evaluator is retained. This theorem says nothing about changing
    its rules or granting a candidate new effects in the outside world. -/
theorem refines_run (h : Refines c) (hp : invoke c p a = .tt) :
    Typed (run p) a ∧ Value (run p) := by
  have ht := check_spec.mp (h p a hp)
  exact ⟨run_preservation p ht, run_value ht⟩

/-- These refuter domains have no accepted closed terms at all. -/
theorem no_box_bot (p : Term) : ¬ Typed p (.box .bot) := by
  intro hp
  exact consistency (.app (.atom (.e .bot)) p)
    (typed_app.mpr ⟨.box .bot, rfl, hp⟩)

theorem no_opposed (p : Term) : ¬ Typed p .opposed := by
  intro hp
  exact consistency (.app (.atom .h1) p)
    (typed_app.mpr ⟨.opposed, rfl, hp⟩)

theorem seal_bot_rejects (p : Term) :
    run (.app (.atom (.seal .bot)) (.raw p)) = .none (.box .bot) := by
  rw [seal_exec, checker_h0]
  rfl

theorem pair_rejects (a : Ty) (p q : Term) :
    run (.app (.app (.app (.atom .checkPair) (.raw p)) (.raw q)) (.type a)) =
      .none .opposed := by
  rw [pair_exec, checker_h1]
  rfl

def pairTy : Ty := .arr .raw (.arr .raw (.arr .typeCode (.option .opposed)))

/-- Existing object code that discards all three arguments without checking
    them. It retains the ordinary Option literal; this is not a BCKI compiler. -/
def constantPair : Term :=
  .app (.atom (.k (.arr .raw (.arr .typeCode (.option .opposed))) .raw))
    (.app (.atom (.k (.arr .typeCode (.option .opposed)) .raw))
      (.app (.atom (.k (.option .opposed) .typeCode)) (.none .opposed)))

theorem constantPair_typed : check constantPair pairTy = true := rfl

theorem constantPair_exec (a : Ty) (p q : Term) :
    run (.app (.app (.app constantPair (.raw p)) (.raw q)) (.type a)) =
      .none .opposed := by
  simp [constantPair, run, step, contract]

/-- Exact equivalence at the raw-call interface, justified by the existing
    consistency proof. Not equality of source syntax or of checked quotations. -/
theorem constantPair_equivalent (a : Ty) (p q : Term) :
    run (.app (.app (.app (.atom .checkPair) (.raw p)) (.raw q)) (.type a)) =
    run (.app (.app (.app constantPair (.raw p)) (.raw q)) (.type a)) := by
  rw [pair_rejects, constantPair_exec]

end RawReflection.Review
