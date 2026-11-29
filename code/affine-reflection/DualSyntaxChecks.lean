/- Acceptance specifications for all-size dual syntax comparison. -/
import DualSyntax
open Bcki Bcki.Expr Bcki.Dual

example (a b : Tree) :
    Red (ap (ap equal (encode a)) (encode b)) (answer (same a b)) :=
  equal_correct a b
example (a b : Tree) : same a b = true ↔ a = b := same_iff a b
example (a : Tree) : closed (encode a) = true := encode_closed a
example : closed equal = true := equal_closed

#print axioms equal_correct
#print axioms same_iff
#print axioms encode_closed

example : Red (ap (ap equal mixedViews) (encode (.leaf true))) yes := mixed_accepts
example (tree : Tree) : nodes (encode tree) ≤ 144 * branches tree + 51 :=
  encode_size tree

#print axioms mixed_accepts
#print axioms encode_size

example (tree : Tree) : decode (encode tree) = some tree := encode_round_trip tree
#print axioms encode_round_trip
