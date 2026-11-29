/- Acceptance specifications written before the affine compiler proof. -/
import Bcki
open Bcki Bcki.Expr

example (x : Nat) (t out u : Expr) (env : Nat → Expr)
    (h : bracket x t = some out) :
    Red (ap (inst env out) u) (inst (update env x u) t) :=
  bracket_correct x t out env u h

example : bracket 0 (ap (var 0) (var 0)) = none := rfl
example : bracket 0 (var 0) = some i := rfl
example : bracket 0 (ap (var 0) k) = some (ap (ap c i) k) := rfl
example : bracket 0 (ap k (var 0)) = some (ap (ap b k) i) := rfl

#print axioms bracket_correct

example (xs : List Nat) (t out : Expr) (env args : Nat → Expr)
    (h : brackets xs t = some out) :
    Red (apps (inst env out) xs args) (inst (updates env xs args) t) :=
  brackets_correct xs t out env args h

example (t : Expr) (env : Nat → Expr) (h : closed t = true) :
    inst env t = t := inst_closed t env h
