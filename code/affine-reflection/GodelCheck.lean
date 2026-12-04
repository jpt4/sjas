import RawMachine
open RawReflection

/-- No accepted closed program has the Goedel type G (G ≅ Box G -o Bot).
    A closed g may be written twice in source, so U g <g> would be a Bot proof. -/
theorem no_godel (g : Term) (h : Typed g .g) : False :=
  consistency (.app (.app (.atom .unfold) g) (.quote g)) (by
    rw [typed_app]
    refine ⟨.box .g, ?_, ?_⟩
    · rw [typed_app]; exact ⟨.g, rfl, h⟩
    · show (infer g).map Ty.box = some (.box .g); rw [h]; rfl)

/-- Hence no accepted refutation of provability of G either: F would turn it into G. -/
theorem no_godel_refutation (r : Term) (h : Typed r (.arr (.box .g) .bot)) : False :=
  no_godel (.app (.atom .fold) r) (by rw [typed_app]; exact ⟨_, rfl, h⟩)

/-- Yet the machine accepts its own consistency statement Box Bot -o Bot. -/
example : Typed (.atom (.e .bot)) (.arr (.box .bot) .bot) := rfl

#print axioms no_godel
#print axioms no_godel_refutation
