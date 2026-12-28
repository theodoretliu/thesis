import ShapeCalculus.Examples

/-!
The build fails if a theorem comes to depend on anything but Lean's own axioms.
-/

/--
info: 'ShapeCalculus.soundness' depends on axioms: [propext, Classical.choice, Quot.sound]
-/
#guard_msgs in #print axioms ShapeCalculus.soundness

/--
info: 'ShapeCalculus.Examples.program_ok' depends on axioms: [propext, Classical.choice, Quot.sound]
-/
#guard_msgs in #print axioms ShapeCalculus.Examples.program_ok

/--
info: 'ShapeCalculus.Examples.wrong_untypable' depends on axioms: [propext, Classical.choice, Quot.sound]
-/
#guard_msgs in #print axioms ShapeCalculus.Examples.wrong_untypable
