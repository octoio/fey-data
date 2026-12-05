(* The values both the checks of this pipeline and the game read. Written here once: the Rust
   emitter puts them in fey_data's generated/constants.rs and fey-rs uses them from there. *)

(* How far scenery (and any light the client places) keeps from an anchor: a spawn point, a
   portal, the quest board or the middle of a zone. The footprint of a lamp (a pack model, 0.45)
   plus an adventurer's (0.4) plus the width of one more body (0.8) so a hero can stand there and
   turn without the lamp in them: 1.65, rounded up. *)
let decor_clearance = 2.0

(* The radius of a body by character type, before the x scale of its data variant: what the
   movement of the game gives a character whose data sets no [body_radius]. *)
let radius_adventurer = 0.4
let radius_slime = 0.5
let radius_boar = 0.6
let radius_beast = 0.6

(* The body radii the navigation grids of a stage are baked for, smallest first: a stage's
   [corridor_body_class] names one of them. *)
let nav_classes = [ 0.5; 0.75; 1.0; 1.5; 2.25; 3.5 ]
