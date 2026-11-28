/-
Close the typing-evidence gap for the existing four-step cycle. This separate
relation adds exactly W's usual contraction type to the original declarative
core. It is never used by the safe machine or its consistency proof.
-/
import Soundness
namespace AffineReflection.UnsafeTyping
open Tm Ty

def AtomTy : Prim → Ty → Prop
  | .w, t => ∃ a b, t = arr (arr a (arr a b)) (arr a b)
  | p, t => AffineReflection.AtomTy p t

def Typed : Tm → Ty → Prop
  | atom p, a => AtomTy p a
  | ap f x, b => ∃ a, Typed f (arr a b) ∧ Typed x a
  | qt t, b => ∃ a, b = box a ∧ Typed t a

private theorem u_typed : Typed (atom .u) (arr g (arr (box g) bot)) := rfl
private theorem e_typed : Typed (atom .e) (arr (box g) g) := ⟨g, rfl⟩

private theorem bue_typed :
    Typed (ap (ap (atom .b) (atom .u)) (atom .e))
      (arr (box g) (arr (box g) bot)) :=
  ⟨arr (box g) g,
    ⟨arr g (arr (box g) bot),
      ⟨box g, g, arr (box g) bot, rfl⟩, u_typed⟩, e_typed⟩

private theorem wbue_typed :
    Typed (ap (atom .w) (ap (ap (atom .b) (atom .u)) (atom .e)))
      (arr (box g) bot) :=
  ⟨arr (box g) (arr (box g) bot), ⟨box g, bot, rfl⟩, bue_typed⟩

theorem h_typed : Typed h g := ⟨arr (box g) bot, rfl, wbue_typed⟩

private theorem quote_h_typed : Typed (qt h) (box g) := ⟨g, rfl, h_typed⟩

theorem loop0_typed : Typed loop0 bot :=
  ⟨box g, ⟨g, u_typed, h_typed⟩, quote_h_typed⟩

theorem loop1_typed : Typed loop1 bot := ⟨box g, wbue_typed, quote_h_typed⟩

theorem loop2_typed : Typed loop2 bot :=
  ⟨box g, ⟨box g, bue_typed, quote_h_typed⟩, quote_h_typed⟩

theorem loop3_typed : Typed loop3 bot :=
  ⟨box g, ⟨g, u_typed, box g, e_typed, quote_h_typed⟩, quote_h_typed⟩

/-- Every state in the already proved infinite reduction cycle has Bot type. -/
theorem cycle_typed (n : Nat) : Typed (cycle n) bot := by
  have hlt := Nat.mod_lt n (by decide : 0 < 4)
  have cases : n % 4 = 0 ∨ n % 4 = 1 ∨ n % 4 = 2 ∨ n % 4 = 3 := by omega
  rcases cases with hn | hn | hn | hn
  · simpa [cycle, hn] using loop0_typed
  · simpa [cycle, hn] using loop1_typed
  · simpa [cycle, hn] using loop2_typed
  · simpa [cycle, hn] using loop3_typed

end AffineReflection.UnsafeTyping
