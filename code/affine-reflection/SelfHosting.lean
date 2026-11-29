/-
Obstructions to self-hosting under specific interfaces. The first theorem
concerns the current typed BCKI fragment. The second concerns ANY checker
whose target-type argument factors through a finite set. Neither theorem
quantifies over all untyped BCKI encodings. The application to standard
finite set models of simply typed BCKI is explained separately in the note.
-/
import RawMachine
namespace RawReflection.SelfHosting

/-- Exactly the existing annotated BCKI constants and application. -/
inductive Pure : Term → Prop where
  | i (a : Ty) : Pure (.atom (.i a))
  | k (a b : Ty) : Pure (.atom (.k a b))
  | b (a b c : Ty) : Pure (.atom (.b a b c))
  | c (a b c : Ty) : Pure (.atom (.c a b c))
  | app : Pure f → Pure x → Pure (.app f x)

/-- A separating logical interpretation, not a semantics of the full
    reflected language. Pure BCKI respects it; its extra primitives need not. -/
def proposition : Ty → Prop
  | .arr a b => proposition a → proposition b
  | .bool => False
  | _ => True

theorem pure_valid (hp : Pure t) (ht : Typed t a) : proposition a := by
  induction hp generalizing a with
  | i =>
    simp only [Typed, infer, opType, Option.some.injEq] at ht
    subst a
    exact fun x => x
  | k =>
    simp only [Typed, infer, opType, Option.some.injEq] at ht
    subst a
    exact fun x _ => x
  | b =>
    simp only [Typed, infer, opType, Option.some.injEq] at ht
    subst a
    exact fun f g x => f (g x)
  | c =>
    simp only [Typed, infer, opType, Option.some.injEq] at ht
    subst a
    exact fun f x y => f y x
  | app _ _ ihf ihx =>
    obtain ⟨arg, hf, hx⟩ := typed_app.mp ht
    exact ihf hf (ihx hx)

/-- The unchanged primitive-data interface cannot have a pure BCKI body.
    Reencoding the data changes this obligation and requires another argument. -/
theorem no_pure_checker (hp : Pure c) :
    ¬ Typed c (.arr .raw (.arr .typeCode .bool)) := by
  intro ht
  exact pure_valid hp ht True.intro True.intro

/-- The actual checker distinguishes all type codes using just this probe. -/
theorem check_none_option (a b : Ty) :
    check (.none a) (.option b) = decide (a = b) := by
  simp [check, infer]

/-- Infinitely many distinct finite types, already in the current language. -/
def tower : Nat → Ty
  | 0 => .unit
  | n + 1 => .option (tower n)

theorem tower_injective {i j : Nat} : tower i = tower j → i = j := by
  induction i generalizing j with
  | zero =>
    cases j with
    | zero => intro _; rfl
    | succ j => intro h; cases h
  | succ i ih =>
    cases j with
    | zero => intro h; cases h
    | succ j =>
      intro h
      exact congrArg Nat.succ (ih (Ty.option.inj h))

/-- Constructive pigeonhole argument. Delete the value at index zero,
    compress the remaining range, and recurse on the finite bound. -/
theorem no_bounded_injection (n : Nat) :
    ∀ f : Nat → Nat, (∀ i, f i < n) →
      (∀ i j, f i = f j → i = j) → False := by
  induction n with
  | zero =>
    intro f bound _
    have h := bound 0
    omega
  | succ n ih =>
    intro f bound injective
    have different (i : Nat) : f (i + 1) ≠ f 0 := by
      intro h
      have bad := injective (i + 1) 0 h
      omega
    let g (i : Nat) := if f (i + 1) < f 0 then f (i + 1) else f (i + 1) - 1
    have smaller (i : Nat) : g i < n := by
      have hb := bound (i + 1)
      have hb0 := bound 0
      have hd := different i
      dsimp [g]
      split <;> omega
    have still_injective (i j : Nat) (heq : g i = g j) : i = j := by
      have hi := different i
      have hj := different j
      have original : f (i + 1) = f (j + 1) := by
        by_cases li : f (i + 1) < f 0 <;>
          by_cases lj : f (j + 1) < f 0 <;>
          simp only [g, li, lj, ↓reduceIte] at heq <;> omega
      have h := injective (i + 1) (j + 1) original
      omega
    exact ih g smaller still_injective

/-- No finite abstraction of ALL target type codes can support this exact
    checker, even if `classify` has unrestricted access to the raw program.
    This is a semantic finite-factorization obstruction, not a syntax-size
    bound and not a claim about arbitrary untyped target representations. -/
theorem no_finite_typecode (n : Nat) (encode : Ty → Fin n)
    (classify : Term → Fin n → Bool) :
    ¬ (∀ p a, classify p (encode a) = check p a) := by
  intro correct
  let f (i : Nat) := (encode (.option (tower i))).val
  apply no_bounded_injection n f (fun i => (encode (.option (tower i))).isLt)
  intro i j equal
  have code_equal : encode (.option (tower i)) = encode (.option (tower j)) :=
    Fin.ext equal
  have same_answer :
      check (.none (tower i)) (.option (tower i)) =
      check (.none (tower i)) (.option (tower j)) := by
    rw [← correct, ← correct, code_equal]
  have accepted : check (.none (tower i)) (.option (tower j)) = true := by
    rw [← same_answer]
    simp [check_none_option]
  have same_type : tower i = tower j := by
    simpa [check_none_option] using accepted
  exact tower_injective same_type

end RawReflection.SelfHosting
