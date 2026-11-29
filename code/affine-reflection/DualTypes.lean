/- ADR-0012: faithful serialization of every constructor of the actual Ty.
The host decoder is used to prove injectivity, not by the BCKI comparator.
-/
import DualSyntax
import RawMachine
namespace Bcki.DualTypes
open Expr Dual RawReflection

def tagTree : Nat → Tree
  | 0 => .leaf false
  | n + 1 => .node (.leaf true) (tagTree n)

def readTag : Tree → Option Nat
  | .leaf false => some 0
  | .node (.leaf true) t => (readTag t).map Nat.succ
  | _ => none

theorem tag_round_trip (n : Nat) : readTag (tagTree n) = some n := by
  induction n with
  | zero => rfl
  | succ n ih => simp only [tagTree, readTag, ih, Option.map_some]

def typeTree : Ty → Tree
  | .bot => .node (tagTree 0) (.leaf false)
  | .unit => .node (tagTree 1) (.leaf false)
  | .g => .node (tagTree 2) (.leaf false)
  | .raw => .node (tagTree 3) (.leaf false)
  | .typeCode => .node (tagTree 4) (.leaf false)
  | .bool => .node (tagTree 5) (.leaf false)
  | .opposed => .node (tagTree 6) (.leaf false)
  | .arr a z => .node (tagTree 7) (.node (typeTree a) (typeTree z))
  | .box a => .node (tagTree 8) (typeTree a)
  | .option a => .node (tagTree 9) (typeTree a)

def atomPayload (payload : Tree) (ty : Ty) : Option Ty :=
  match payload with | .leaf false => some ty | _ => none

def treeType : Tree → Option Ty
  | .leaf _ => none
  | .node tag payload =>
    match readTag tag with
    | some 0 => atomPayload payload .bot
    | some 1 => atomPayload payload .unit
    | some 2 => atomPayload payload .g
    | some 3 => atomPayload payload .raw
    | some 4 => atomPayload payload .typeCode
    | some 5 => atomPayload payload .bool
    | some 6 => atomPayload payload .opposed
    | some 7 =>
      match payload with
      | .node a z => do return .arr (← treeType a) (← treeType z)
      | _ => none
    | some 8 => (treeType payload).map Ty.box
    | some 9 => (treeType payload).map Ty.option
    | _ => none

theorem type_round_trip (ty : Ty) : treeType (typeTree ty) = some ty := by
  induction ty <;>
    simp_all [typeTree, treeType, tagTree, readTag, atomPayload]
  all_goals
    rename_i a ih
    cases ht : typeTree a <;> simp_all [treeType, readTag]

theorem type_injective {a z : Ty} (h : typeTree a = typeTree z) : a = z := by
  have e := congrArg treeType h
  rw [type_round_trip, type_round_trip] at e
  exact Option.some.inj e

theorem same_type (a z : Ty) : same (typeTree a) (typeTree z) = decide (a = z) := by
  cases h : same (typeTree a) (typeTree z) with
  | false =>
    have ne : a ≠ z := by
      intro e
      have eqt : same (typeTree a) (typeTree z) = true :=
        (same_iff _ _).mpr (congrArg typeTree e)
      rw [h] at eqt
      cases eqt
    exact (decide_eq_false ne).symm
  | true =>
    have e := type_injective ((same_iff _ _).mp h)
    exact (decide_eq_true e).symm

/-- Exact equality on all actual target types, implemented by fixed BCKI. -/
theorem type_equal_correct (a z : Ty) :
    Red (ap (ap equal (encode (typeTree a))) (encode (typeTree z)))
      (answer (decide (a = z))) := by
  rw [← same_type]
  exact equal_correct _ _

end Bcki.DualTypes
