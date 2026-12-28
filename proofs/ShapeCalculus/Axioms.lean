import ShapeCalculus.Discharge
import ShapeCalculus.Examples
import ShapeCalculus.Inference
import ShapeCalculus.ListFns

/-!
The build fails if a theorem comes to depend on anything but Lean's own axioms.
-/

/--
info: 'ShapeCalculus.soundness' depends on axioms: [propext, Classical.choice, Quot.sound]
-/
#guard_msgs in #print axioms ShapeCalculus.soundness

/--
info: 'ShapeCalculus.inferred_sound' depends on axioms: [propext, Classical.choice, Quot.sound]
-/
#guard_msgs in #print axioms ShapeCalculus.inferred_sound

/--
info: 'ShapeCalculus.call_matched' depends on axioms: [propext, Classical.choice, Quot.sound]
-/
#guard_msgs in #print axioms ShapeCalculus.call_matched

/--
info: 'ShapeCalculus.list_fns_sound' depends on axioms: [propext, Classical.choice, Quot.sound]
-/
#guard_msgs in #print axioms ShapeCalculus.list_fns_sound

/--
info: 'ShapeCalculus.Bcast.sound' depends on axioms: [propext, Classical.choice, Quot.sound]
-/
#guard_msgs in #print axioms ShapeCalculus.Bcast.sound

/--
info: 'ShapeCalculus.Examples.program_ok' depends on axioms: [propext, Classical.choice, Quot.sound]
-/
#guard_msgs in #print axioms ShapeCalculus.Examples.program_ok

/--
info: 'ShapeCalculus.Examples.wrong_untypable' depends on axioms: [propext, Classical.choice, Quot.sound]
-/
#guard_msgs in #print axioms ShapeCalculus.Examples.wrong_untypable

/--
info: 'ShapeCalculus.Examples.once_untypable' depends on axioms: [propext, Classical.choice, Quot.sound]
-/
#guard_msgs in #print axioms ShapeCalculus.Examples.once_untypable

/--
info: 'ShapeCalculus.checkFn_sound' depends on axioms: [propext, Classical.choice, Quot.sound]
-/
#guard_msgs in #print axioms ShapeCalculus.checkFn_sound

/--
info: 'ShapeCalculus.confirm_sound' depends on axioms: [propext, Classical.choice, Quot.sound]
-/
#guard_msgs in #print axioms ShapeCalculus.confirm_sound

/--
info: 'ShapeCalculus.confirmed' depends on axioms: [propext, Classical.choice, Quot.sound]
-/
#guard_msgs in #print axioms ShapeCalculus.confirmed
