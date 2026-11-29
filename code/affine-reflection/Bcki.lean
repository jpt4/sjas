/-
ADR-0012: open BCKI syntax and a verified affine bracket compiler.
Variables are construction-time placeholders only. The reduction relation
contains exactly the four combinator rules, contexts, and finite composition.
The compiler is proved correct under arbitrary simultaneous instantiation;
it does not depend on typing, normalization, or a host equality oracle.
-/
namespace Bcki

inductive Expr where
  | var : Nat → Expr
  | i | k | b | c
  | ap : Expr → Expr → Expr
  deriving DecidableEq, Repr

open Expr

/-- Finite directed reduction, including zero steps and contextual steps. -/
inductive Red : Expr → Expr → Prop where
  | refl : Red t t
  | i : Red (ap i x) x
  | k : Red (ap (ap k x) y) x
  | b : Red (ap (ap (ap b f) g) x) (ap f (ap g x))
  | c : Red (ap (ap (ap c f) x) y) (ap (ap f y) x)
  | trans : Red t u → Red u v → Red t v
  | left : Red f g → Red (ap f x) (ap g x)
  | right : Red x y → Red (ap f x) (ap f y)

def uses (x : Nat) : Expr → Bool
  | var y => x == y
  | ap f a => uses x f || uses x a
  | _ => false

/-- Reject contraction; compile absent, left-only and right-only occurrences. -/
def bracket (x : Nat) (t : Expr) : Option Expr :=
  if uses x t then
    match t with
    | var _ => some i
    | ap f a =>
      if uses x f then
        if uses x a then none
        else (bracket x f).map (fun f' => ap (ap c f') a)
      else (bracket x a).map (fun a' => ap (ap b f) a')
    | _ => none
  else some (ap k t)

/-- Simultaneous replacement of construction-time variables by target terms. -/
def inst (env : Nat → Expr) : Expr → Expr
  | var x => env x
  | ap f a => ap (inst env f) (inst env a)
  | i => i
  | k => k
  | b => b
  | c => c

def update (env : Nat → Expr) (x : Nat) (u : Expr) (y : Nat) : Expr :=
  if x = y then u else env y

theorem inst_absent (x : Nat) (t : Expr) (env : Nat → Expr) (u : Expr)
    (h : uses x t = false) : inst (update env x u) t = inst env t := by
  induction t with
  | var y => simp_all [uses, inst, update]
  | ap f a ihf iha =>
    simp only [uses, Bool.or_eq_false_iff] at h
    simp only [inst, ihf h.1, iha h.2]
  | i | k | b | c => rfl

/-- Every successful compilation simulates substitution by BCKI reduction. -/
theorem bracket_correct (x : Nat) (t out : Expr) (env : Nat → Expr) (u : Expr)
    (h : bracket x t = some out) :
    Red (ap (inst env out) u) (inst (update env x u) t) := by
  induction t generalizing out with
  | var y =>
    cases hxy : (x == y) with
    | false =>
      simp [bracket, uses, hxy] at h
      subst out
      rw [inst_absent x (var y) env u hxy]
      exact .k
    | true =>
      have e : x = y := of_decide_eq_true hxy
      subst y
      -- Keep the explicit Boolean equality: generic BEq.rfl simplification
      -- currently selects Nat order instances with Classical.choice.
      simp only [bracket, uses, hxy, ite_true, Option.some.injEq] at h
      subst out
      simpa [inst, update] using (Red.i (x := u))
  | i | k | b | c =>
    simp [bracket, uses] at h
    subst out
    exact .k
  | ap f a ihf iha =>
    cases hf : uses x f <;> cases ha : uses x a
    · simp [bracket, uses, hf, ha] at h
      subst out
      rw [inst_absent x (ap f a) env u (by simp [uses, hf, ha])]
      exact .k
    · cases hc : bracket x a with
      | none => simp [bracket, uses, hf, ha, hc] at h
      | some a' =>
        simp [bracket, uses, hf, ha, hc] at h
        subst out
        simp only [inst, inst_absent x f env u hf]
        exact .trans .b (.right (iha a' hc))
    · cases hc : bracket x f with
      | none => simp [bracket, uses, hf, ha, hc] at h
      | some f' =>
        simp [bracket, uses, hf, ha, hc] at h
        subst out
        simp only [inst, inst_absent x a env u ha]
        exact .trans .c (.left (ihf f' hc))
    · simp [bracket, uses, hf, ha] at h

/-- Successive source abstractions and target applications, outermost first. -/
def brackets : List Nat → Expr → Option Expr
  | [], t => some t
  | x :: xs, t => (brackets xs t).bind (bracket x)

def apps (t : Expr) : List Nat → (Nat → Expr) → Expr
  | [], _ => t
  | x :: xs, args => apps (ap t (args x)) xs args

def updates (env : Nat → Expr) : List Nat → (Nat → Expr) → (Nat → Expr)
  | [], _ => env
  | x :: xs, args => updates (update env x (args x)) xs args

theorem Red.apps (h : Red t u) (xs : List Nat) (args : Nat → Expr) :
    Red (Bcki.apps t xs args) (Bcki.apps u xs args) := by
  induction xs generalizing t u with
  | nil => exact h
  | cons x xs ih => exact ih (.left h)

/-- A multi-argument compiler theorem; no distinct-variable assumption needed. -/
theorem brackets_correct (xs : List Nat) (t out : Expr) (env args : Nat → Expr)
    (h : brackets xs t = some out) :
    Red (apps (inst env out) xs args) (inst (updates env xs args) t) := by
  induction xs generalizing out env with
  | nil =>
    simp only [brackets, Option.some.injEq] at h
    subst out
    exact .refl
  | cons x xs ih =>
    cases hrest : brackets xs t with
    | none => simp [brackets, hrest] at h
    | some inner =>
      simp only [brackets, hrest, Option.bind_some] at h
      exact .trans ((bracket_correct x inner out env (args x) h).apps xs args)
        (ih inner (update env x (args x)) hrest)

/-- Closed target syntax has only B, C, K, I and application. -/
def closed : Expr → Bool
  | var _ => false
  | ap f a => closed f && closed a
  | _ => true

theorem inst_closed (t : Expr) (env : Nat → Expr) (h : closed t = true) :
    inst env t = t := by
  induction t with
  | var _ => simp [closed] at h
  | i | k | b | c => rfl
  | ap f a ihf iha =>
    simp only [closed, Bool.and_eq_true] at h
    simp only [inst, ihf h.1, iha h.2]

end Bcki
