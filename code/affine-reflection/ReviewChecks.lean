/- Acceptance specifications written before the review proof extensions. -/
import RawReview
import UnsafeTyping
open RawReflection RawReflection.Review

-- Both constant functions have the checker's interface, while only rejecting
-- everything meets the one-way acceptance condition.
example : check (constantChecker true) checkerTy = true := constantChecker_typed true
example : check (constantChecker false) checkerTy = true := constantChecker_typed false
example : invoke (constantChecker true) (.junk 17) .bot = .tt :=
  constantChecker_exec true _ _
example : check (.junk 17) .bot = false := by decide
example : ¬ Refines (constantChecker true) := acceptAll_not_refines
example : ∃ c, check c checkerTy = true ∧ invoke c c checkerTy = .tt ∧ ¬ Refines c :=
  self_check_not_refines
example : Refines (constantChecker false) := rejectAll_refines
example : ¬ Faithful (constantChecker false) := rejectAll_not_faithful
example : Faithful (.atom .check) := builtin_faithful

-- These are all-input statements, rather than a finite enumeration of probes.
example (c p : Term) (h : Refines c) : invoke c p .bot ≠ .tt :=
  refines_no_bot h p
example (c p q : Term) (a : Ty) (h : Refines c) :
    ¬ (invoke c p a = .tt ∧ invoke c q (.arr a .bot) = .tt) :=
  refines_no_pair h a p q
example (p : Term) : run (.app (.atom (.seal .bot)) (.raw p)) =
    .none (.box .bot) := seal_bot_rejects p
example (a : Ty) (p q : Term) :
    run (.app (.app (.app (.atom .checkPair) (.raw p)) (.raw q)) (.type a)) =
    run (.app (.app (.app constantPair (.raw p)) (.raw q)) (.type a)) :=
  constantPair_equivalent a p q
example : check constantPair pairTy = true := constantPair_typed

-- The same four terms already used in the reduction-cycle proof must have
-- Bot type in the separate relation whose only added primitive typing is W.
example : AffineReflection.UnsafeTyping.Typed AffineReflection.loop0
    AffineReflection.Ty.bot := AffineReflection.UnsafeTyping.loop0_typed
example (n : Nat) : AffineReflection.UnsafeTyping.Typed
    (AffineReflection.cycle n) AffineReflection.Ty.bot :=
  AffineReflection.UnsafeTyping.cycle_typed n

#print axioms typed_checker_not_refines
#print axioms self_check_not_refines
#print axioms refines_run
#print axioms refines_no_pair
#print axioms seal_bot_rejects
#print axioms no_box_bot
#print axioms no_opposed
#print axioms constantPair_equivalent
#print axioms AffineReflection.UnsafeTyping.cycle_typed
