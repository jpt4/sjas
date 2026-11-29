/- Acceptance specifications for the self-hosting obstruction review. -/
import SelfHosting
open RawReflection RawReflection.SelfHosting

example (c : Term) (hp : Pure c) :
    ¬ Typed c (.arr .raw (.arr .typeCode .bool)) := no_pure_checker hp
example (a b : Ty) : check (.none a) (.option b) = decide (a = b) :=
  check_none_option a b
example : check (.none .unit) (.option .unit) = true := by decide
example : check (.none .unit) (.option (.option .unit)) = false := by decide
example (i j : Nat) : tower i = tower j → i = j := tower_injective
example (n : Nat) (encode : Ty → Fin n) (classify : Term → Fin n → Bool) :
    ¬ (∀ p a, classify p (encode a) = check p a) :=
  no_finite_typecode n encode classify

#print axioms pure_valid
#print axioms no_pure_checker
#print axioms check_none_option
#print axioms tower_injective
#print axioms no_bounded_injection
#print axioms no_finite_typecode
