/- The equality component must cover every actual RawMachine type code. -/
import DualTypes
open Bcki Bcki.Expr Bcki.Dual Bcki.DualTypes RawReflection

example (a : Ty) : treeType (typeTree a) = some a := type_round_trip a
example (a z : Ty) : typeTree a = typeTree z → a = z := type_injective
example (a z : Ty) :
    Red (ap (ap equal (encode (typeTree a))) (encode (typeTree z)))
      (answer (decide (a = z))) := type_equal_correct a z

#print axioms type_round_trip
#print axioms type_injective
#print axioms type_equal_correct
