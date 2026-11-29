/-
ADR-0012: a fixed pure-BCKI comparator for unbounded finite syntax trees.
Both input views are built from fixed affine constructor programs. The
negative view is a specialized matcher, not passive data or a full checker.
This file proves directed reduction for all finite inputs, not an equation
using a primitive host comparison rule. Tree equality appears only in the
metatheoretic specification of the resulting Church Boolean.
-/
import Bcki
namespace Bcki.Dual
open Expr

def lam (xs : List Nat) (body : Expr) : Expr := (brackets xs body).getD i
def yes : Expr := k
def no : Expr := ap k i
def answer : Bool → Expr | true => yes | false => no

def andBody : Expr := ap (ap (var 0) (var 1)) no
def conj : Expr := lam [0, 1] andBody
def pairBody : Expr := ap (ap (var 2) (var 0)) (var 1)
def pair : Expr := lam [0, 1, 2] pairBody
def pf : Expr := lam [0, 1, 2] (var 0)
def pt : Expr := lam [0, 1, 2] (var 1)
def pnBody : Expr := ap (ap (var 4) (var 0)) (var 1)
def pn : Expr := lam [0, 1, 2, 3, 4] pnBody
def discard : Expr := lam [0, 1] no
def nfBody : Expr := ap (ap (ap (var 0) yes) no) discard
def ntBody : Expr := ap (ap (ap (var 0) no) yes) discard
def nf : Expr := lam [0] nfBody
def nt : Expr := lam [0] ntBody
def handlerBody : Expr :=
  ap (ap conj (ap (var 0) (var 3))) (ap (var 1) (var 4))
def handler : Expr := lam [3, 4] handlerBody
def nnBody : Expr := ap (ap (ap (var 2) no) no) handler
def nn : Expr := lam [0, 1, 2] nnBody
def selectBody : Expr := ap (var 3) (var 4)
def select : Expr := lam [4, 5] selectBody
def compareBody : Expr := ap (var 1) select
def compare : Expr := lam [2, 3] compareBody
def equalBody : Expr := ap (var 0) compare
def equal : Expr := lam [0, 1] equalBody

-- Compiler success and purity are kernel computations on fixed programs.
-- No admitted fallback from lam's getD is used in any execution theorem.
theorem conj_closed : closed conj = true := by decide
theorem pair_closed : closed pair = true := by decide
theorem pf_closed : closed pf = true := by decide
theorem pt_closed : closed pt = true := by decide
theorem pn_closed : closed pn = true := by decide
theorem discard_closed : closed discard = true := by decide
theorem nf_closed : closed nf = true := by decide
theorem nt_closed : closed nt = true := by decide
theorem nn_closed : closed nn = true := by decide
theorem equal_closed : closed equal = true := by decide

@[simp] theorem inst_yes (env : Nat → Expr) : inst env yes = yes := rfl
@[simp] theorem inst_no (env : Nat → Expr) : inst env no = no := rfl
@[simp] theorem inst_conj (env : Nat → Expr) : inst env conj = conj :=
  inst_closed conj env conj_closed
@[simp] theorem inst_discard (env : Nat → Expr) : inst env discard = discard :=
  inst_closed discard env discard_closed

/-- Run a closed compiled function under a chosen argument assignment. -/
theorem compiled_run (xs : List Nat) (body program : Expr)
    (hc : brackets xs body = some program) (hp : closed program = true)
    (args : Nat → Expr) :
    Red (apps program xs args) (inst (updates (fun _ => i) xs args) body) := by
  have h := brackets_correct xs body program (fun _ => i) args hc
  rw [inst_closed program (fun _ => i) hp] at h
  exact h

theorem conj_run (p q : Expr) : Red (ap (ap conj p) q) (ap (ap p q) no) := by
  simpa [apps, updates, inst, update, andBody] using
    compiled_run [0, 1] andBody conj (by rfl) conj_closed
      (fun x => if x = 0 then p else q)

theorem pair_run (p n callback : Expr) :
    Red (ap (ap (ap pair p) n) callback) (ap (ap callback p) n) := by
  simpa [apps, updates, inst, update, pairBody] using
    compiled_run [0, 1, 2] pairBody pair (by rfl) pair_closed
      (fun x => if x = 0 then p else if x = 1 then n else callback)

theorem pf_run (f t n : Expr) : Red (ap (ap (ap pf f) t) n) f := by
  simpa [apps, updates, inst, update] using
    compiled_run [0, 1, 2] (var 0) pf (by rfl) pf_closed
      (fun x => if x = 0 then f else if x = 1 then t else n)

theorem pt_run (f t n : Expr) : Red (ap (ap (ap pt f) t) n) t := by
  simpa [apps, updates, inst, update] using
    compiled_run [0, 1, 2] (var 1) pt (by rfl) pt_closed
      (fun x => if x = 0 then f else if x = 1 then t else n)

theorem pn_run (l r f t n : Expr) :
    Red (ap (ap (ap (ap (ap pn l) r) f) t) n) (ap (ap n l) r) := by
  simpa [apps, updates, inst, update, pnBody] using
    compiled_run [0, 1, 2, 3, 4] pnBody pn (by rfl) pn_closed
      (fun x => if x = 0 then l else if x = 1 then r else
        if x = 2 then f else if x = 3 then t else n)

theorem nf_run (x : Expr) : Red (ap nf x) (ap (ap (ap x yes) no) discard) := by
  simpa [apps, updates, nfBody, inst, update] using
    compiled_run [0] nfBody nf (by rfl) nf_closed (fun _ => x)

theorem nt_run (x : Expr) : Red (ap nt x) (ap (ap (ap x no) yes) discard) := by
  simpa [apps, updates, ntBody, inst, update] using
    compiled_run [0] ntBody nt (by rfl) nt_closed (fun _ => x)

theorem discard_run (left right : Expr) : Red (ap (ap discard left) right) no := by
  simpa [apps, updates] using
    compiled_run [0, 1] no discard (by rfl) discard_closed
      (fun x => if x = 0 then left else right)

/-- These environments name the closures left by partial application. -/
def nodeEnv (l r x : Expr) : Nat → Expr :=
  updates (fun _ => i) [0, 1, 2]
    (fun v => if v = 0 then l else if v = 1 then r else x)

theorem nn_run (l r x : Expr) :
    Red (ap (ap (ap nn l) r) x)
      (ap (ap (ap x no) no) (inst (nodeEnv l r x) handler)) := by
  simpa [apps, updates, nnBody, inst, update, nodeEnv] using
    compiled_run [0, 1, 2] nnBody nn (by rfl) nn_closed
      (fun v => if v = 0 then l else if v = 1 then r else x)

theorem handler_run (env : Nat → Expr) (p q : Expr) :
    Red (ap (ap (inst env handler) p) q)
      (ap (ap conj (ap (env 0) p)) (ap (env 1) q)) := by
  simpa [apps, updates, handlerBody, inst, update] using
    brackets_correct [3, 4] handlerBody handler env
      (fun v => if v = 3 then p else q) (by rfl)

def equalEnv (left right : Expr) : Nat → Expr :=
  updates (fun _ => i) [0, 1] (fun v => if v = 0 then left else right)

theorem equal_run (left right : Expr) :
    Red (ap (ap equal left) right) (ap left (inst (equalEnv left right) compare)) := by
  simpa [apps, updates, equalBody, inst, update, equalEnv] using
    compiled_run [0, 1] equalBody equal (by rfl) equal_closed
      (fun v => if v = 0 then left else right)

def compareEnv (env : Nat → Expr) (p n : Expr) : Nat → Expr :=
  updates env [2, 3] (fun v => if v = 2 then p else n)

theorem compare_run (env : Nat → Expr) (p n : Expr) :
    Red (ap (ap (inst env compare) p) n)
      (ap (env 1) (inst (compareEnv env p n) select)) := by
  simpa [apps, updates, compareBody, inst, update, compareEnv] using
    brackets_correct [2, 3] compareBody compare env
      (fun v => if v = 2 then p else n) (by rfl)

theorem select_run (env : Nat → Expr) (p n : Expr) :
    Red (ap (ap (inst env select) p) n) (ap (env 3) p) := by
  simpa [apps, updates, selectBody, inst, update] using
    brackets_correct [4, 5] selectBody select env
      (fun v => if v = 4 then p else n) (by rfl)

inductive Tree where
  | leaf : Bool → Tree
  | node : Tree → Tree → Tree
  deriving DecidableEq, Repr

def positive : Tree → Expr
  | .leaf false => pf
  | .leaf true => pt
  | .node l r => ap (ap pn (positive l)) (positive r)

def negative : Tree → Expr
  | .leaf false => nf
  | .leaf true => nt
  | .node l r => ap (ap nn (negative l)) (negative r)

def encode (tree : Tree) : Expr := ap (ap pair (positive tree)) (negative tree)

def same : Tree → Tree → Bool
  | .leaf x, .leaf y => x == y
  | .node l r, .node p q => same l p && same r q
  | _, _ => false

theorem same_iff (left right : Tree) : same left right = true ↔ left = right := by
  induction left generalizing right with
  | leaf bit => cases right <;> simp [same]
  | node l r ihl ihr => cases right <;> simp [same, ihl, ihr]

theorem positive_closed (tree : Tree) : closed (positive tree) = true := by
  induction tree with
  | leaf bit => cases bit <;> first | exact pf_closed | exact pt_closed
  | node l r ihl ihr => simp [positive, closed, pn_closed, ihl, ihr]

theorem negative_closed (tree : Tree) : closed (negative tree) = true := by
  induction tree with
  | leaf bit => cases bit <;> first | exact nf_closed | exact nt_closed
  | node l r ihl ihr => simp [negative, closed, nn_closed, ihl, ihr]

theorem encode_closed (tree : Tree) : closed (encode tree) = true := by
  simp [encode, closed, pair_closed, positive_closed, negative_closed]

theorem conj_correct (left right : Bool) :
    Red (ap (ap conj (answer left)) (answer right)) (answer (left && right)) := by
  apply Red.trans (conj_run _ _)
  cases left <;> cases right
  · exact .trans (.left .k) .i
  · exact .trans (.left .k) .i
  · exact .k
  · exact .k

/-- The negative view compares structurally against any positive view. -/
theorem negative_correct (left right : Tree) :
    Red (ap (negative left) (positive right)) (answer (same left right)) := by
  induction left generalizing right with
  | leaf bit =>
    cases bit <;> cases right with
    | leaf other =>
      cases other
      all_goals first
        | exact .trans (nf_run _) (pf_run _ _ _)
        | exact .trans (nf_run _) (pt_run _ _ _)
        | exact .trans (nt_run _) (pf_run _ _ _)
        | exact .trans (nt_run _) (pt_run _ _ _)
    | node l r =>
      first
        | exact .trans (nf_run _) (.trans (pn_run _ _ _ _ _) (discard_run _ _))
        | exact .trans (nt_run _) (.trans (pn_run _ _ _ _ _) (discard_run _ _))
  | node l r ihl ihr =>
    apply Red.trans (nn_run (negative l) (negative r) (positive right))
    cases right with
    | leaf bit =>
      cases bit
      · exact pf_run _ _ _
      · exact pt_run _ _ _
    | node p q =>
      apply Red.trans (pn_run _ _ _ _ _)
      apply Red.trans (handler_run _ _ _)
      exact .trans (.left (.right (ihl p)))
        (.trans (.right (ihr q)) (conj_correct (same l p) (same r q)))

/-- Selection behavior is unconditional; view agreement is an input invariant. -/
theorem equal_views (p n q m : Expr) :
    Red (ap (ap equal (ap (ap pair p) n)) (ap (ap pair q) m)) (ap n q) := by
  apply Red.trans (equal_run _ _)
  apply Red.trans (pair_run _ _ _)
  apply Red.trans (compare_run _ _ _)
  apply Red.trans (pair_run _ _ _)
  exact select_run _ _ _

/-- One fixed pure comparator works for all finite input sizes. -/
theorem equal_correct (left right : Tree) :
    Red (ap (ap equal (encode left)) (encode right)) (answer (same left right)) :=
  .trans (equal_views _ _ _ _) (negative_correct left right)

/-- Deliberately inconsistent views: false as data, true as a matcher. -/
def mixedViews : Expr := ap (ap pair pf) nt

theorem mixed_accepts : Red (ap (ap equal mixedViews) (encode (.leaf true))) yes :=
  .trans (equal_views _ _ _ _) (.trans (nt_run _) (pt_run _ _ _))

def nodes : Expr → Nat
  | ap f x => nodes f + nodes x + 1
  | _ => 1

def branches : Tree → Nat
  | .leaf _ => 0
  | .node l r => branches l + branches r + 1

theorem positive_size (tree : Tree) : nodes (positive tree) ≤ 42 * branches tree + 9 := by
  induction tree with
  | leaf bit => cases bit <;> decide
  | node l r ihl ihr =>
    have hpn : nodes pn = 31 := by decide
    simp only [positive, branches, nodes, hpn]
    omega

theorem negative_size (tree : Tree) : nodes (negative tree) ≤ 102 * branches tree + 21 := by
  induction tree with
  | leaf bit => cases bit <;> decide
  | node l r ihl ihr =>
    have hnn : nodes nn = 79 := by decide
    simp only [negative, branches, nodes, hnn]
    omega

/-- Representation cost is linear in tree size, counting duplicate occurrences. -/
theorem encode_size (tree : Tree) : nodes (encode tree) ≤ 144 * branches tree + 51 := by
  have hp := positive_size tree
  have hn := negative_size tree
  have hpair : nodes pair = 19 := by decide
  simp only [encode, nodes, hpair]
  omega

/-- Invert the *unreduced* constructor view by inspecting target syntax.
This is a metatheoretic decoder, not part of the object comparator. -/
def viewTree (term : Expr) : Option Tree :=
  if term = pf then some (.leaf false)
  else if term = pt then some (.leaf true)
  else match term with
    | ap (ap ctor l) r =>
      if ctor = pn then do return .node (← viewTree l) (← viewTree r)
      else none
    | _ => none

theorem positive_round_trip (tree : Tree) : viewTree (positive tree) = some tree := by
  induction tree with
  | leaf bit => cases bit <;> decide
  | node l r ihl ihr =>
    have hpn : nodes pn = 31 := by decide
    have hpf : nodes pf = 9 := by decide
    have hpt : nodes pt = 7 := by decide
    have nepf : ap (ap pn (positive l)) (positive r) ≠ pf := by
      intro e
      have h := congrArg nodes e
      simp only [nodes, hpn, hpf] at h
      omega
    have nept : ap (ap pn (positive l)) (positive r) ≠ pt := by
      intro e
      have h := congrArg nodes e
      simp only [nodes, hpn, hpt] at h
      omega
    simp only [positive, viewTree, if_neg nepf, if_neg nept, ite_true]
    rw [ihl, ihr]
    rfl

/-- Recover the positive view, without claiming to validate the negative view. -/
def decode : Expr → Option Tree
  | ap (ap ctor p) _ => if ctor = pair then viewTree p else none
  | _ => none

theorem encode_round_trip (tree : Tree) : decode (encode tree) = some tree := by
  simp only [encode, decode, ite_true, positive_round_trip]

end Bcki.Dual
