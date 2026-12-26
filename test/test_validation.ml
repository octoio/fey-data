open Alcotest
open Data.Common_t
open Data.Validation

(* Test data creation helpers *)
let make_vector3 x y z = { x; y; z }
let make_size width height = { width; height }
let make_int_range (min : int) (max : int) : int_range = { min; max }
let make_float_range (min : float) (max : float) : float_range = { min; max }

let stage_lighting_tests =
  let look = Data.Stage_j.stage_look_of_string
    {|{"paint":"Grass","backdrop":"Grass","torches":[],"light":{
      "moon":1,"ambient":0,"lamps":1,"moon_colour":[0,0,1],"ambient_colour":[0,1,0],
      "sky":[1,1,1],"fog":[1,2],"sun":[10,0],
      "dark":false,"lantern":false,"outside":true,"indoor":false}}|}
  in
  let moon = look.light in
  let ambient = { moon with moon = 0.; ambient = 1. } in
  let valid look = Data.Stage_v.validate_stage [] { Test_fixtures.minimal_stage with look } = None in
  let case name expected light =
    name, `Quick, fun () -> check bool name expected (valid (Some { look with light }))
  in
  [ ("absent look", `Quick, fun () -> check bool "optional" true (valid None));
    case "moon alone with zero rotation" true { moon with tone_reference = Some true };
    case "ambient alone" true ambient;
    case "negative elevation crosses zero at sunset" false { moon with sun = -18., 0. };
    case "zero elevation" false { moon with sun = 0., 10. };
    case "daylight without moon" false { ambient with tone_reference = Some true };
    case "daylight with negative moon" false { ambient with tone_reference = Some true; moon = -1. };
    case "lamps alone" false { moon with moon = 0. };
    case "moon intensity with only ambient colour" false { moon with moon_colour = 0., 0., 0. };
    case "ambient intensity with no positive ambient channel" false
      { ambient with ambient_colour = -1., 0., 0. }
  ]
;;

let stage_pour_tests =
  let ring within : Data.Stage_t.pour_ring =
    { within; cover = 0.2; sheet = 0.3; drip = 0.4; torch = 0.1; pool = 0.; candles = 1.; floors = [ 3.; 0. ] }
  in
  let valid pour =
    let look = Data.Stage_j.stage_look_of_string
      {|{"paint":"Slab","backdrop":"Stone","torches":[],
        "dress":{"rock_shell":false,"slab_floor":true,"door_frames":false,"channel_dress":false},"light":{
        "moon":1,"ambient":0,"lamps":1,"moon_colour":[0,0,1],"ambient_colour":[0,1,0],
        "sky":[1,1,1],"fog":[1,2],"sun":[10,0],
        "dark":false,"lantern":false,"outside":true,"indoor":false}}|}
    in
    let dress = Option.map (fun (d : Data.Stage_t.stage_dress) -> { d with pour }) look.dress in
    Data.Stage_v.validate_stage [] { Test_fixtures.minimal_stage with look = Some { look with dress } } = None
  in
  let case name expected pour = name, `Quick, fun () -> check bool name expected (valid pour) in
  let one r = Some [ r ] in
  [ case "a stage nothing was poured over" true None;
    case "rings from the inner one out" true (Some [ ring 0.3; ring 0.7; ring 1. ]);
    case "a ring inside the one before it" false (Some [ ring 0.7; ring 0.3 ]);
    case "two rings that reach as far" false (Some [ ring 0.5; ring 0.5 ]);
    case "a ring past the outer wall" false (one (ring 1.2));
    case "a share above 1" false (one { (ring 1.) with cover = 1.1 });
    case "a share below 0" false (one { (ring 1.) with candles = -0.1 });
    case "a share that is no number" false (one { (ring 1.) with torch = Float.nan });
    case "a floor weight below 0" false (one { (ring 1.) with floors = [ 1.; -1. ] }) ]
;;

let test_faction_relation_validation () =
  let open Data.Balance_t in
  let hostile = { a = `Adventurers; b = `Wilds; relation = `Hostile } in
  check bool "self relation rejected" false (validate_faction_relations [{ hostile with b = `Adventurers }]);
  check bool "duplicate unordered pair rejected" false
    (validate_faction_relations [hostile; { hostile with a = `Wilds; b = `Adventurers }]);
  check bool "distinct pairs accepted" true
    (validate_faction_relations [hostile; { hostile with a = `Wilds; b = `Slimes }])
;;

(* #38: the progression and threat blocks of the Global balance, one refusal of each kind *)
let balance_ok b = Data.Balance_v.validate_balance [] b = None
let shipped_balance = Test_fixtures.minimal_balance
let progression_with f = { shipped_balance with progression = f shipped_balance.progression }

let test_balance_tuning_accepts_the_shipped_numbers () =
  check bool "the shipped numbers" true (balance_ok shipped_balance)
;;

let test_balance_tuning_refuses_a_number_not_above_zero () =
  check bool "kill XP of 0" false (balance_ok (progression_with (fun p -> { p with kill_xp = 0.0 })));
  check bool "a negative heal threat" false
    (balance_ok { shipped_balance with threat = { shipped_balance.threat with heal = -1.0 } });
  check bool "a default chart that does not grow" false
    (balance_ok
       (progression_with (fun p -> { p with default_xp_chart = { p.default_xp_chart with growth = 0.0 } })))
;;

let test_balance_tuning_refuses_no_points_per_level () =
  check bool "0 points per level" false (balance_ok (progression_with (fun p -> { p with points_per_level = 0 })))
;;

let test_balance_tuning_refuses_a_share_above_one () =
  check bool "a kill XP step above 1" false
    (balance_ok (progression_with (fun p -> { p with kill_xp_level_step = 1.5 })));
  check bool "a kill XP floor above 1" false (balance_ok (progression_with (fun p -> { p with kill_xp_floor = 1.1 })))
;;

let test_balance_tuning_refuses_a_cooldown_cut_cap_above_one () =
  check bool "a cooldown cut cap above 1" false
    (balance_ok
       (progression_with (fun p ->
          { p with skill_defaults = { p.skill_defaults with cooldown_per_level_max = 1.2 } })))
;;

let loot_with f = { shipped_balance with loot = f shipped_balance.loot }

let test_balance_loot_refuses_a_book_chance_outside_zero_one () =
  check bool "a book chance above 1" false (balance_ok (loot_with (fun l -> { l with skill_book_chance = 1.5 })));
  check bool "a negative book chance" false (balance_ok (loot_with (fun l -> { l with skill_book_chance = -0.1 })));
  check bool "a book chance of 0" true (balance_ok (loot_with (fun l -> { l with skill_book_chance = 0.0 })))
;;

let test_balance_loot_refuses_no_pick_options () =
  check bool "0 pick options" false (balance_ok (loot_with (fun l -> { l with pick_options = 0 })))
;;

let test_balance_loot_refuses_a_loot_range_not_above_zero () =
  check bool "a loot range of 0" false (balance_ok (loot_with (fun l -> { l with loot_range = 0.0 })));
  check bool "a negative loot range" false (balance_ok (loot_with (fun l -> { l with loot_range = -3.0 })))
;;

let survival_with f = { shipped_balance with survival = f shipped_balance.survival }

let test_balance_survival_refuses_no_flask_charges () =
  check bool "0 flask charges" false
    (balance_ok (survival_with (fun s -> { s with flask = { s.flask with charges = 0 } })))
;;

let test_balance_survival_refuses_a_fraction_outside_zero_one () =
  let flask f = survival_with (fun s -> { s with flask = f s.flask }) in
  let revive f = survival_with (fun s -> { s with revive = f s.revive }) in
  check bool "a flask heal of 0" false (balance_ok (flask (fun f -> { f with heal_fraction = 0.0 })));
  check bool "a flask heal above 1" false (balance_ok (flask (fun f -> { f with heal_fraction = 1.2 })));
  check bool "a revive mana share of 0" false (balance_ok (revive (fun r -> { r with mana_fraction = 0.0 })));
  check bool "a revive cost above 1" false (balance_ok (revive (fun r -> { r with cost_fraction = 1.5 })));
  check bool "a revive cost of 1" true (balance_ok (revive (fun r -> { r with cost_fraction = 1.0 })))
;;

(* #541: the delirium chances are shares *)
let test_balance_delirium_refuses_a_chance_outside_zero_one () =
  let delirium f = balance_ok { shipped_balance with delirium = f shipped_balance.delirium } in
  check bool "a chance per point above 1" false (delirium (fun d -> { d with chance_per_point = 1.5 }));
  check bool "a negative chance per point" false (delirium (fun d -> { d with chance_per_point = -0.1 }));
  check bool "a highest chance above 1" false (delirium (fun d -> { d with max_chance = 1.2 }));
  check bool "a negative highest chance" false (delirium (fun d -> { d with max_chance = -0.5 }));
  check bool "chances of 0 and 1" true (delirium (fun d -> { d with chance_per_point = 0.0; max_chance = 1.0 }))
;;

(* #541: the unease is strong from one point at least *)
let test_balance_delirium_refuses_a_strong_unease_below_one_point () =
  let delirium f = balance_ok { shipped_balance with delirium = f shipped_balance.delirium } in
  check bool "strong from 0 points" false (delirium (fun d -> { d with strong_points = 0 }));
  check bool "strong from 1 point" true (delirium (fun d -> { d with strong_points = 1 }))
;;

(* #541: the shrine's reward and delirium chances share one draw, so they sum to 1 at most *)
let test_balance_sacrifice_shrine_chances_sum_to_one_at_most () =
  let shrine f =
    balance_ok
      { shipped_balance with
        delirium = { shipped_balance.delirium with shrine = f shipped_balance.delirium.shrine }
      }
  in
  check bool "the shipped shrine" true (shrine Fun.id);
  check bool "0.7 and 0.4" false (shrine (fun s -> { s with reward_chance = 0.7; delirium_chance = 0.4 }));
  check bool "0.6 and 0.4" true (shrine (fun s -> { s with reward_chance = 0.6; delirium_chance = 0.4 }));
  check bool "a boon chance above 1" false (shrine (fun s -> { s with boon_chance = 1.5 }));
  check bool "a place chance below 0" false (shrine (fun s -> { s with place_chance = -0.1 }));
  check bool "no delirium point" false (shrine (fun s -> { s with delirium_points = 0 }))
;;

let test_balance_survival_refuses_a_duration_not_above_zero () =
  let flask f = survival_with (fun s -> { s with flask = f s.flask }) in
  check bool "a heal over 0 s" false (balance_ok (flask (fun f -> { f with heal_secs = 0.0 })));
  check bool "a negative cooldown" false (balance_ok (flask (fun f -> { f with cooldown_secs = -1.0 })));
  check bool "a revive of 0 s" false
    (balance_ok (survival_with (fun s -> { s with revive = { s.revive with channel_secs = 0.0 } })));
  check bool "a globe lifetime of 0 s" false
    (balance_ok (survival_with (fun s -> { s with globe = { s.globe with lifetime_secs = 0.0 } })))
;;

let combat_with f = { shipped_balance with combat = f shipped_balance.combat }

let test_balance_combat_refuses_a_cap_outside_zero_one () =
  let mitigation f = combat_with (fun c -> { c with mitigation = f c.mitigation }) in
  let level f = combat_with (fun c -> { c with level_difference = f c.level_difference }) in
  check bool "a mitigation cap of 0" false (balance_ok (mitigation (fun m -> { m with cap = 0.0 })));
  check bool "a mitigation cap of 1" false (balance_ok (mitigation (fun m -> { m with cap = 1.0 })));
  check bool "a level damage limit of 0" false (balance_ok (level (fun l -> { l with damage_limit = 0.0 })));
  check bool "a level damage limit above 1" false (balance_ok (level (fun l -> { l with damage_limit = 1.5 })))
;;

let test_balance_combat_refuses_a_rate_not_above_zero () =
  check bool "a mitigation decay of 0" false
    (balance_ok (combat_with (fun c -> { c with mitigation = { c.mitigation with decay = 0.0 } })));
  check bool "a negative level damage step" false
    (balance_ok
       (combat_with (fun c -> { c with level_difference = { c.level_difference with damage_step = -0.03 } })))
;;

let test_balance_combat_refuses_attack_speed_limits_out_of_order () =
  let speed min max = combat_with (fun c -> { c with attack_speed = { min; max } }) in
  check bool "a lowest attack speed of 0" false (balance_ok (speed 0.0 4.0));
  check bool "a lowest attack speed equal to the highest" false (balance_ok (speed 2.0 2.0));
  check bool "a lowest attack speed above the highest" false (balance_ok (speed 4.0 0.25))
;;

let test_balance_combat_refuses_a_diminishing_window_not_above_zero () =
  check bool "a diminishing window of 0 s" false
    (balance_ok (combat_with (fun c -> { c with diminishing = { c.diminishing with window_secs = 0.0 } })))
;;

let test_balance_combat_refuses_no_trap () =
  check bool "no trap out" false (balance_ok (combat_with (fun c -> { c with traps_out = 0 })))
;;

(* H209 (#565 on fey-rs): the taunt lead, search, revive range, globe reach and boss control share are data *)
let test_balance_refuses_the_moved_rules_out_of_range () =
  let threat f = balance_ok { shipped_balance with threat = f shipped_balance.threat } in
  check bool "a taunt lead of 0" false (threat (fun t -> { t with taunt_lead = 0.0 }));
  check bool "a search of 0 s" false (threat (fun t -> { t with search_secs = 0.0 }));
  check bool "a revive range of 0" false
    (balance_ok (survival_with (fun s -> { s with revive = { s.revive with range = 0.0 } })));
  check bool "a globe reach of 0" false
    (balance_ok (survival_with (fun s -> { s with globe = { s.globe with touch_radius = 0.0 } })));
  let boss boss_scale = balance_ok (combat_with (fun c -> { c with diminishing = { c.diminishing with boss_scale } })) in
  check bool "a boss control share of 0" false (boss 0.0);
  check bool "a boss control share above 1" false (boss 1.5);
  check bool "a boss control share of 1" true (boss 1.0)
;;

(* H209 (#565 on fey-rs): the lamp post and escort rules are positive *)
let test_balance_refuses_quest_rules_not_above_zero () =
  let rules f = balance_ok { shipped_balance with quest_rules = f shipped_balance.quest_rules } in
  check bool "the shipped rules" true (rules Fun.id);
  check bool "a lamp lit in 0 s" false (rules (fun r -> { r with light_secs = 0.0 }));
  check bool "a smother radius of 0" false (rules (fun r -> { r with smother_radius = 0.0 }));
  check bool "a post range of 0" false (rules (fun r -> { r with post_range = 0.0 }));
  check bool "a lead clearance of 0" false (rules (fun r -> { r with lead_clearance = 0.0 }))
;;

(* H209 (#565 on fey-rs): the interact reaches are positive *)
let test_balance_refuses_an_interact_reach_not_above_zero () =
  let reach f = balance_ok { shipped_balance with interact = f shipped_balance.interact } in
  check bool "the shipped reaches" true (reach Fun.id);
  check bool "a margin of 0" false (reach (fun r -> { r with margin = 0.0 }));
  check bool "a lamp reach of 0" false (reach (fun r -> { r with lamp_reach = 0.0 }));
  check bool "a shrine reach of 0" false (reach (fun r -> { r with shrine_reach = 0.0 }));
  check bool "a lever reach of 0" false (reach (fun r -> { r with lever_reach = 0.0 }));
  check bool "a chest reach of 0" false (reach (fun r -> { r with chest_reach = 0.0 }));
  check bool "a portal range of 0" false (reach (fun r -> { r with portal_range = 0.0 }));
  check bool "a board range of 0" false (reach (fun r -> { r with board_range = 0.0 }))
;;

(* H211 (#565 on fey-rs): the authored mean hit is positive *)
let test_balance_refuses_a_reference_hit_not_above_zero () =
  let hit f = balance_ok { shipped_balance with reference_hit = f shipped_balance.reference_hit } in
  check bool "the shipped mean hit" true (hit Fun.id);
  check bool "a mean base of 0" false (hit (fun h -> { h with mean_base = 0.0 }));
  check bool "a mean ratio of 0" false (hit (fun h -> { h with mean_ratio = 0.0 }))
;;

let test_balance_combat_refuses_bad_diminishing_steps () =
  let steps steps = combat_with (fun c -> { c with diminishing = { c.diminishing with steps } }) in
  check bool "no step" false (balance_ok (steps []));
  check bool "a step above 1" false (balance_ok (steps [1.5; 0.5]));
  check bool "a negative step" false (balance_ok (steps [1.0; -0.5]));
  check bool "a step larger than the one before" false (balance_ok (steps [1.0; 0.25; 0.5]));
  check bool "one step" true (balance_ok (steps [1.0]));
  check bool "four steps, one of 0" true (balance_ok (steps [1.0; 0.5; 0.25; 0.0]))
;;

let make_entity_reference
  ?(owner = "test_owner")
  ?(entity_type = `Weapon)
  ?(key = "test_key")
  ?(version = 1)
  ()
  =
  let id =
    create_id_from
      ~owner
      ~entity_type:(Data.Entity_util.string_of_entity_type entity_type)
      ~key
      ~version
  in
  { owner; entity_type; key; version; id }
;;

(* Basic validation function tests *)
module BasicValidationTests = struct
  let test_int_min () =
    check bool "int_min valid" true (int_min 5 10);
    check bool "int_min invalid" false (int_min 10 5);
    check bool "int_min equal" true (int_min 5 5)
  ;;

  let test_int_max () =
    check bool "int_max valid" true (int_max 10 5);
    check bool "int_max invalid" false (int_max 5 10);
    check bool "int_max equal" true (int_max 5 5)
  ;;

  let test_int_between () =
    check bool "int_between valid" true (int_between 1 10 5);
    check bool "int_between invalid low" false (int_between 1 10 0);
    check bool "int_between invalid high" false (int_between 1 10 11);
    check bool "int_between edge min" true (int_between 1 10 1);
    check bool "int_between edge max" true (int_between 1 10 10)
  ;;

  let test_float_min () =
    check bool "float_min valid" true (float_min 5.0 10.0);
    check bool "float_min invalid" false (float_min 10.0 5.0);
    check bool "float_min equal" true (float_min 5.0 5.0)
  ;;

  let test_float_max () =
    check bool "float_max valid" true (float_max 10.0 5.0);
    check bool "float_max invalid" false (float_max 5.0 10.0);
    check bool "float_max equal" true (float_max 5.0 5.0)
  ;;

  let test_float_between () =
    check bool "float_between valid" true (float_between 1.0 10.0 5.0);
    check bool "float_between invalid low" false (float_between 1.0 10.0 0.5);
    check bool "float_between invalid high" false (float_between 1.0 10.0 10.5);
    check bool "float_between edge min" true (float_between 1.0 10.0 1.0);
    check bool "float_between edge max" true (float_between 1.0 10.0 10.0)
  ;;
end

(* String validation tests *)
module StringValidationTests = struct
  let test_string_starts_with () =
    check
      bool
      "string_starts_with valid"
      true
      (string_starts_with "test" "test_file.json");
    check
      bool
      "string_starts_with invalid"
      false
      (string_starts_with "test" "other_file.json");
    check bool "string_starts_with empty prefix" true (string_starts_with "" "any_string")
  ;;

  let test_string_ends_with () =
    check bool "string_ends_with valid" true (string_ends_with ".json" "test_file.json");
    check bool "string_ends_with invalid" false (string_ends_with ".json" "test_file.txt");
    check bool "string_ends_with empty suffix" true (string_ends_with "" "any_string")
  ;;

  let test_plain_message () =
    check bool "plain text" true (plain_message "The howling stops, and 2 < 3 holds...");
    check bool "empty" false (plain_message "");
    check bool "plain_text allows empty" true (plain_text "");
    check bool "plain_text rejects a tag" false (plain_text "a <b>bold</b> word");
    check bool "italic tag" false (plain_message "<i>The howling stops.</i>");
    check bool "colour tag" false (plain_message "A <color=\"red\">wolf</color> howls")
  ;;

  let test_string_max_length () =
    check bool "string_max_length valid" true (string_max_length 10 "short");
    check bool "string_max_length invalid" false (string_max_length 3 "toolong");
    check bool "string_max_length equal" true (string_max_length 5 "exact")
  ;;

  let test_string_min_length () =
    check bool "string_min_length valid" true (string_min_length 3 "hello");
    check bool "string_min_length invalid" false (string_min_length 10 "short");
    check bool "string_min_length equal" true (string_min_length 5 "exact")
  ;;

  let test_string_length_between () =
    check bool "string_length_between valid" true (string_length_between 3 10 "hello");
    check
      bool
      "string_length_between invalid short"
      false
      (string_length_between 5 10 "hi");
    check
      bool
      "string_length_between invalid long"
      false
      (string_length_between 3 5 "toolongstring");
    check bool "string_length_between edge min" true (string_length_between 3 10 "abc");
    check
      bool
      "string_length_between edge max"
      true
      (string_length_between 3 10 "abcdefghij")
  ;;
end

(* Vector and geometry validation tests *)
module GeometryValidationTests = struct
  let test_vector3_between () =
    let min_vec = make_vector3 0.0 0.0 0.0 in
    let max_vec = make_vector3 10.0 10.0 10.0 in
    let valid_vec = make_vector3 5.0 5.0 5.0 in
    let invalid_vec = make_vector3 5.0 5.0 15.0 in
    check bool "vector3_between valid" true (vector3_between min_vec max_vec valid_vec);
    check
      bool
      "vector3_between invalid z"
      false
      (vector3_between min_vec max_vec invalid_vec);
    check bool "vector3_between edge case" true (vector3_between min_vec max_vec max_vec)
  ;;

  let test_size_between () =
    let min_size = make_size 100 100 in
    let max_size = make_size 500 500 in
    let valid_size = make_size 300 300 in
    let invalid_size = make_size 600 300 in
    check bool "size_between valid" true (size_between min_size max_size valid_size);
    check
      bool
      "size_between invalid width"
      false
      (size_between min_size max_size invalid_size);
    check bool "size_between edge case" true (size_between min_size max_size min_size)
  ;;
end

(* Range validation tests *)
module RangeValidationTests = struct
  let test_float_range_between () =
    let outer_range = make_float_range 0.0 10.0 in
    let valid_range = make_float_range 2.0 8.0 in
    let invalid_range_min = make_float_range (-1.0) 5.0 in
    let invalid_range_max = make_float_range 5.0 15.0 in
    let invalid_range_order = make_float_range 8.0 2.0 in
    check
      bool
      "float_range_between valid"
      true
      (float_range_between outer_range valid_range);
    check
      bool
      "float_range_between invalid min"
      false
      (float_range_between outer_range invalid_range_min);
    check
      bool
      "float_range_between invalid max"
      false
      (float_range_between outer_range invalid_range_max);
    check
      bool
      "float_range_between invalid order"
      false
      (float_range_between outer_range invalid_range_order)
  ;;

  let test_int_range_between () =
    let outer_range = make_int_range 0 10 in
    let valid_range = make_int_range 2 8 in
    let invalid_range_min = make_int_range (-1) 5 in
    let invalid_range_max = make_int_range 5 15 in
    let invalid_range_order = make_int_range 8 2 in
    check bool "int_range_between valid" true (int_range_between outer_range valid_range);
    check
      bool
      "int_range_between invalid min"
      false
      (int_range_between outer_range invalid_range_min);
    check
      bool
      "int_range_between invalid max"
      false
      (int_range_between outer_range invalid_range_max);
    check
      bool
      "int_range_between invalid order"
      false
      (int_range_between outer_range invalid_range_order)
  ;;
end

(* List validation tests *)
module ListValidationTests = struct
  let test_list_min_length () =
    check bool "list_min_length valid" true (list_min_length 3 [ 1; 2; 3; 4 ]);
    check bool "list_min_length invalid" false (list_min_length 5 [ 1; 2; 3 ]);
    check bool "list_min_length equal" true (list_min_length 3 [ 1; 2; 3 ]);
    check bool "list_min_length empty" false (list_min_length 1 [])
  ;;
end

(* Entity validation tests *)
module EntityValidationTests = struct
  let test_create_id_from () =
    let expected_id = "test_owner:Weapon:test_key:1" in
    let actual_id =
      create_id_from ~owner:"test_owner" ~entity_type:"Weapon" ~key:"test_key" ~version:1
    in
    check string "create_id_from" expected_id actual_id
  ;;

  let test_validate_entity_definition () =
    (* Valid entity definition *)
    let valid_id =
      create_id_from ~owner:"test_owner" ~entity_type:"Weapon" ~key:"test_key" ~version:1
    in
    check
      bool
      "validate_entity_definition valid"
      true
      (validate_entity_definition
         ~owner:"test_owner"
         ~entity_type:`Weapon
         ~key:"test_key"
         ~version:1
         ~id:valid_id);
    (* Invalid owner (too short) *)
    check
      bool
      "validate_entity_definition invalid owner"
      false
      (validate_entity_definition
         ~owner:"ab"
         ~entity_type:`Weapon
         ~key:"test_key"
         ~version:1
         ~id:valid_id);
    (* Invalid key (contains invalid characters) *)
    check
      bool
      "validate_entity_definition invalid key"
      false
      (validate_entity_definition
         ~owner:"test_owner"
         ~entity_type:`Weapon
         ~key:"test-key!"
         ~version:1
         ~id:valid_id);
    (* Invalid version (zero) *)
    check
      bool
      "validate_entity_definition invalid version"
      false
      (validate_entity_definition
         ~owner:"test_owner"
         ~entity_type:`Weapon
         ~key:"test_key"
         ~version:0
         ~id:valid_id);
    (* Invalid ID mismatch *)
    check
      bool
      "validate_entity_definition invalid id"
      false
      (validate_entity_definition
         ~owner:"test_owner"
         ~entity_type:`Weapon
         ~key:"test_key"
         ~version:1
         ~id:"wrong_id")
  ;;

  let test_validate_entity_reference () =
    let valid_ref = make_entity_reference () in
    check
      bool
      "validate_entity_reference valid"
      true
      (validate_entity_reference valid_ref);
    let invalid_ref = { valid_ref with owner = "ab" } in
    check
      bool
      "validate_entity_reference invalid owner"
      false
      (validate_entity_reference invalid_ref);
    let invalid_ref_version = { valid_ref with version = 0 } in
    check
      bool
      "validate_entity_reference invalid version"
      false
      (validate_entity_reference invalid_ref_version)
  ;;

  let test_entity_reference_of_type () =
    let weapon_ref = make_entity_reference ~entity_type:`Weapon () in
    let skill_ref = make_entity_reference ~entity_type:`Skill () in
    check
      bool
      "entity_reference_of_type correct type"
      true
      (entity_reference_of_type `Weapon weapon_ref);
    check
      bool
      "entity_reference_of_type wrong type"
      false
      (entity_reference_of_type `Weapon skill_ref)
  ;;

  let test_entity_reference_of_type_if_some () =
    let weapon_ref = make_entity_reference ~entity_type:`Weapon () in
    check
      bool
      "entity_reference_of_type_if_some None"
      true
      (entity_reference_of_type_if_some `Weapon None);
    check
      bool
      "entity_reference_of_type_if_some Some correct"
      true
      (entity_reference_of_type_if_some `Weapon (Some weapon_ref));
    check
      bool
      "entity_reference_of_type_if_some Some wrong"
      false
      (entity_reference_of_type_if_some `Skill (Some weapon_ref))
  ;;

  let test_entity_reference_list_of_type () =
    let weapon_refs =
      [ make_entity_reference ~entity_type:`Weapon ~key:"weapon1" ();
        make_entity_reference ~entity_type:`Weapon ~key:"weapon2" ()
      ]
    in
    let mixed_refs =
      [ make_entity_reference ~entity_type:`Weapon ~key:"weapon1" ();
        make_entity_reference ~entity_type:`Skill ~key:"skill1" ()
      ]
    in
    check
      bool
      "entity_reference_list_of_type valid"
      true
      (entity_reference_list_of_type 1 `Weapon weapon_refs);
    check
      bool
      "entity_reference_list_of_type mixed types"
      false
      (entity_reference_list_of_type 1 `Weapon mixed_refs);
    check
      bool
      "entity_reference_list_of_type insufficient length"
      false
      (entity_reference_list_of_type 3 `Weapon weapon_refs);
    check
      bool
      "entity_reference_list_of_type empty list"
      false
      (entity_reference_list_of_type 1 `Weapon [])
  ;;

  let test_validate_offered_items () =
    let gear entity_type key = make_entity_reference ~entity_type ~key () in
    let shell = gear `Equipment "shell" in
    let sword = gear `Weapon "sword" in
    let crown = gear `Equipment "crown" in
    let ring = gear `Equipment "ring" in
    check bool "one piece" true (validate_offered_items [ shell ]);
    check bool "armour and a weapon" true (validate_offered_items [ shell; sword; crown ]);
    check bool "nothing" false (validate_offered_items []);
    check bool "four" false (validate_offered_items [ shell; sword; crown; ring ]);
    check bool "the same twice" false (validate_offered_items [ shell; shell ]);
    check bool "no gear" false (validate_offered_items [ gear `Skill "bolt" ])
  ;;
end

(* File validation tests *)
module FileValidationTests = struct
  let test_validate_file () =
    (* Note: These tests will fail if files don't exist, but test the logic *)
    check
      bool
      "validate_file correct format"
      true
      (string_starts_with "data/" "data/weapons/sword.json"
       && string_ends_with ".json" "data/weapons/sword.json");
    check
      bool
      "validate_file wrong prefix"
      false
      (string_starts_with "data/" "config/weapons/sword.json");
    check
      bool
      "validate_file wrong extension"
      false
      (string_ends_with ".json" "data/weapons/sword.txt")
  ;;
end

(* Test suites *)
let basic_validation_tests =
  [ ("int_min", `Quick, BasicValidationTests.test_int_min);
    ("int_max", `Quick, BasicValidationTests.test_int_max);
    ("int_between", `Quick, BasicValidationTests.test_int_between);
    ("float_min", `Quick, BasicValidationTests.test_float_min);
    ("float_max", `Quick, BasicValidationTests.test_float_max);
    ("float_between", `Quick, BasicValidationTests.test_float_between)
  ]
;;

let string_validation_tests =
  [ ("string_starts_with", `Quick, StringValidationTests.test_string_starts_with);
    ("string_ends_with", `Quick, StringValidationTests.test_string_ends_with);
    ("plain_message", `Quick, StringValidationTests.test_plain_message);
    ("string_max_length", `Quick, StringValidationTests.test_string_max_length);
    ("string_min_length", `Quick, StringValidationTests.test_string_min_length);
    ("string_length_between", `Quick, StringValidationTests.test_string_length_between)
  ]
;;

let geometry_validation_tests =
  [ ("vector3_between", `Quick, GeometryValidationTests.test_vector3_between);
    ("size_between", `Quick, GeometryValidationTests.test_size_between)
  ]
;;

let range_validation_tests =
  [ ("float_range_between", `Quick, RangeValidationTests.test_float_range_between);
    ("int_range_between", `Quick, RangeValidationTests.test_int_range_between)
  ]
;;

let list_validation_tests =
  [ ("list_min_length", `Quick, ListValidationTests.test_list_min_length) ]
;;

let test_a_spawn_cannot_assault_and_target_the_adventurers () =
  let spawn adventurer assault =
    { Data.Spawn_t.spawn_count = 1;
      character = make_entity_reference ~entity_type:`Character ();
      anchor = make_entity_reference ~entity_type:`Anchor ();
      target_adventurer_on_spawn = adventurer;
      tier_adds = None;
      assault
    }
  in
  let doors = Some (make_entity_reference ~entity_type:`Character ()) in
  check bool "no order, no flag" true (validate_spawn (spawn false None));
  check bool "the flag alone" true (validate_spawn (spawn true None));
  check bool "an order alone" true (validate_spawn (spawn false doors));
  check bool "an order and the flag together are invalid" false (validate_spawn (spawn true doors))
;;

let test_ambient_and_skittish_need_the_right_kind_of_character () =
  let base = Test_fixtures.minimal_character in
  let skittish = Some { Data.Character_t.alarm_radius = 8.0; stroll_pace = 0.4; wild = None } in
  let ok c = validate_character_body c in
  check bool "a plain character" true (ok base);
  check bool "an ambient Folk" true (ok { base with ambient = Some true; faction = Some `Folk });
  check bool "an ambient Neutral" true (ok { base with ambient = Some true; faction = Some `Neutral });
  check bool "an ambient monster is invalid" false (ok { base with ambient = Some true; faction = Some `Wilds });
  check bool "an ambient structure is invalid" false
    (ok { base with ambient = Some true; faction = Some `Folk; structure = Some true });
  check bool "a skittish Folk" true (ok { base with skittish; faction = Some `Folk });
  let wild = Some { Data.Character_t.alarm_radius = 10.0; stroll_pace = 0.25; wild = Some true } in
  check bool "a wild skittish Folk (a deer)" true (ok { base with skittish = wild; faction = Some `Folk });
  check bool "a wild one is still Folk only" false (ok { base with skittish = wild; faction = Some `Neutral });
  check bool "a skittish Neutral is invalid" false (ok { base with skittish; faction = Some `Neutral });
  check bool "a skittish character with no faction is invalid" false (ok { base with skittish });
  check bool "a skittish character with a skill is invalid" false
    (ok
       { base with
         skittish;
         faction = Some `Folk;
         skills = [ Test_fixtures.minimal_entity_reference ] });
  let hit_and_run = Some true in
  let rooted = Some true in
  check bool "a rooted monster" true (ok { base with rooted; faction = Some `Wilds });
  check bool "a rooted monster reached from its own room only" true
    (ok { base with rooted; own_room_only = Some true; faction = Some `Wilds });
  check bool "one that walks out of its room is reached from everywhere" false
    (ok { base with own_room_only = Some true; faction = Some `Wilds });
  check bool "a kill may pay nothing" true (Data.Validation.float_share_below_one 0.);
  check bool "a kill that pays all of it says nothing" false (Data.Validation.float_share_below_one 1.);
  check bool "a kill never costs XP" false (Data.Validation.float_share_below_one (-0.1));
  let bolt = make_entity_reference ~entity_type:`Skill () in
  check bool "a rooted monster with a skill for casters" true
    (ok { base with rooted; at_casters = Some bolt; skills = [ bolt ]; faction = Some `Wilds });
  check bool "one that does not know it" false
    (ok { base with rooted; at_casters = Some bolt; skills = []; faction = Some `Wilds });
  check bool "one that walks" false
    (ok { base with at_casters = Some bolt; skills = [ bolt ]; faction = Some `Wilds });
  check bool "a rooted structure is invalid" false (ok { base with rooted; structure = Some true });
  check bool "a rooted hit-and-run monster is invalid" false (ok { base with rooted; hit_and_run });
  let step : Data.Character_t.rota_step = { skill = Test_fixtures.minimal_entity_reference; pause = 1. } in
  let phase below : Data.Character_t.rota_phase = { below; opening = []; cycle = [ step ] } in
  check bool "a structure casts no rota" false
    (ok { base with rota = Some [ phase None ]; structure = Some true });
  check bool "a rota of one phase" true (validate_rota (Some [ phase None ]));
  check bool "a rota with falling thresholds" true
    (validate_rota (Some [ phase None; phase (Some 0.5); phase (Some 0.2) ]));
  check bool "a rota without a phase" false (validate_rota (Some []));
  check bool "a first phase with a threshold" false (validate_rota (Some [ phase (Some 0.5) ]));
  check bool "a later phase without one" false (validate_rota (Some [ phase None; phase None ]));
  check bool "thresholds that rise" false (validate_rota (Some [ phase None; phase (Some 0.2); phase (Some 0.5) ]));
  let skill = Test_fixtures.minimal_entity_reference in
  let part skills : Data.Character_t.division_part = { character = { skill with entity_type = `Character }; skills } in
  let division skills =
    Some { Data.Character_t.below = 0.5; seconds = 15.; parts = [ part skills; part skills ]; last_pause = 0.5 }
  in
  let rota = Some [ phase None ] in
  check bool "a boss that divides" true (ok { base with rota; skills = [ skill ]; division = division [ skill ] });
  check bool "a part that takes a skill it has not" false
    (ok { base with rota; skills = []; division = division [ skill ] });
  check bool "one without a rota" false (ok { base with skills = [ skill ]; division = division [ skill ] });
  check bool "a hit-and-run monster" true (ok { base with hit_and_run; faction = Some `Wilds });
  check bool "a hit-and-run structure is invalid" false (ok { base with hit_and_run; structure = Some true });
  check bool "a hit-and-run lurker is invalid" false (ok { base with hit_and_run; lurks = Some true });
  check bool "a hit-and-run animal is invalid" false
    (ok { base with hit_and_run; skittish; faction = Some `Folk })
;;

module QuestNodeIdValidationTests = struct
  let objective ?(optional = false) id =
    `Objective
      { Data.Quest_t.node_type = `Objective;
        id;
        name = "objective";
        metadata = { Data.Common_t.title = "t"; description = "d" };
        is_optional = optional;
        condition = `Teleport { Data.Quest_t.condition_type = `Teleport }
      }
  ;;

  let sequence id children : Data.Quest_t.quest_node_internal =
    `Sequence
      ({ Data.Quest_t.node_type = `Sequence; id; name = "seq"; children }
       : Data.Quest_t.quest_sequence_node)
  ;;

  let parallel id children : Data.Quest_t.quest_node_internal =
    `Parallel
      ({ Data.Quest_t.node_type = `Parallel; id; name = "par"; children }
       : Data.Quest_t.quest_parallel_node)
  ;;

  let quest_with_root root =
    { Data.Quest_t.metadata = { Data.Common_t.title = "t"; description = "d" };
      origin = `QuestBoard;
      difficulty = make_entity_reference ~entity_type:`QuestDifficulty ();
      stage = make_entity_reference ~entity_type:`Stage ();
      root;
      achievement_on_complete = `None;
      required_achievements = [ `None ];
      ends_run = None;
      reward_gold = None
    }
  ;;

  let test_validate_quest_node_ids () =
    check bool "unique ids are valid" true
      (validate_quest_node_ids (quest_with_root (sequence 0 [ objective 1; objective 2 ])));
    check bool "duplicate leaf ids are invalid" false
      (validate_quest_node_ids (quest_with_root (sequence 0 [ objective 1; objective 1 ])));
    check bool "root id colliding with child is invalid" false
      (validate_quest_node_ids (quest_with_root (sequence 1 [ objective 1 ])))
  ;;

  let test_validate_quest_optional_placement () =
    let ok root = validate_quest (quest_with_root root) in
    check bool "an optional objective in a parallel" true
      (ok (parallel 0 [ objective 1; objective ~optional:true 2 ]));
    check bool "an optional objective under a sequence is rejected" false
      (ok (sequence 0 [ objective ~optional:true 1 ]));
    check bool "an optional objective at the root is rejected" false
      (ok (objective ~optional:true 0));
    check bool "an optional grandchild of a parallel is rejected" false
      (ok (parallel 0 [ sequence 1 [ objective ~optional:true 2 ] ]))
  ;;
end

let quest_node_id_validation_tests =
  [ ("validate_quest_node_ids", `Quick, QuestNodeIdValidationTests.test_validate_quest_node_ids);
    ("validate_quest optional placement", `Quick, QuestNodeIdValidationTests.test_validate_quest_optional_placement)
  ]
;;

let spawn_validation_tests =
  [ ("validate_spawn assault", `Quick, test_a_spawn_cannot_assault_and_target_the_adventurers);
    ("validate_character_body", `Quick, test_ambient_and_skittish_need_the_right_kind_of_character);
  ]
;;


module AchievementValidationTests = struct
  let stat ?subject ?subject_tag key : Data.Achievement_t.achievement_condition_internal =
    `Stat
      { Data.Achievement_t.condition_type = `Stat;
        key;
        subject;
        subject_tag;
        op = `Ge;
        value = 1;
        scope = `Lifetime
      }
  ;;

  let unlock ~target kind : Data.Achievement_t.unlock = { Data.Achievement_t.kind; target }

  let achievement condition rewards : Data.Achievement_t.achievement_def =
    { Data.Achievement_t.metadata = { title = "T"; description = "D" };
      hidden = false;
      condition;
      rewards
    }
  ;;

  let skill_unlock = unlock ~target:(make_entity_reference ~entity_type:`Skill ()) `SkillPool

  let test_metric_keys () =
    check bool "snake case" true (achievement_metric_key "boss_kills");
    check bool "upper case" false (achievement_metric_key "BossKills");
    check bool "slash is the subject's job" false (achievement_metric_key "kills/x");
    check bool "empty" false (achievement_metric_key "")
  ;;

  let test_subject_is_entity_or_tag () =
    let r = make_entity_reference ~entity_type:`Character () in
    check bool "entity" true (validate_achievement (achievement (stat ~subject:r "kills") [ skill_unlock ]));
    check bool "tag" true
      (validate_achievement (achievement (stat ~subject_tag:"Boss" "kills_rank") [ skill_unlock ]));
    check bool "both" false
      (validate_achievement
         (achievement (stat ~subject:r ~subject_tag:"Boss" "kills_rank") [ skill_unlock ]));
    let all =
      `All
        ({ Data.Achievement_t.condition_type = `All; children = [ stat "kills" ] }
          : Data.Achievement_t.achievement_condition_all)
    in
    let bad =
      `Any
        ({ Data.Achievement_t.condition_type = `Any;
           children = [ all; stat ~subject:r ~subject_tag:"x" "kills" ]
         }
          : Data.Achievement_t.achievement_condition_any)
    in
    check bool "nested bad" false (validate_achievement (achievement bad [ skill_unlock ]))
  ;;

  let test_unlock_kinds () =
    let ok u = achievement_unlock_ok u in
    let skill = make_entity_reference ~entity_type:`Skill () in
    let class_ = make_entity_reference ~entity_type:`WeaponClass () in
    check bool "skill pool" true (ok (unlock ~target:skill `SkillPool));
    check bool "skill pool wrong type" false (ok (unlock ~target:class_ `SkillPool));
    check bool "weapon class" true (ok (unlock ~target:class_ `WeaponClass));
    check bool "weapon class wrong type" false (ok (unlock ~target:skill `WeaponClass));
    let difficulty = make_entity_reference ~entity_type:`QuestDifficulty () in
    check bool "tier" true (ok (unlock ~target:difficulty `Tier));
    check bool "tier wrong type" false (ok (unlock ~target:skill `Tier));
    let curse = make_entity_reference ~entity_type:`Curse () in
    check bool "curse" true (ok (unlock ~target:curse `Curse));
    check bool "curse wrong type" false (ok (unlock ~target:difficulty `Curse))
  ;;
end

let achievement_validation_tests =
  [ ("metric keys", `Quick, AchievementValidationTests.test_metric_keys);
    ("subject is an entity or a tag", `Quick, AchievementValidationTests.test_subject_is_entity_or_tag);
    ("unlock kinds", `Quick, AchievementValidationTests.test_unlock_kinds)
  ]
;;

module SummonControlValidationTests = struct
  let summon ?lifetime ?controlled ?doorways ?max_alive ?group ?health_share ?damage_share () : Data.Skill_t.skill_action_summon_node =
    { skill_action_node_type = `Summon;
      name = "summon";
      summon_entity = make_entity_reference ~entity_type:`Character ();
      position_offset = make_vector3 0. 0. 0.;
      lifetime;
      max_alive;
      group;
      health_share;
      damage_share;
      controlled;
      along = None; renews = None; doorways; under = None }
  ;;

  let test_validate_summon_control () =
    check bool "plain summon" true (validate_summon_control (summon ()));
    check
      bool
      "controlled with a lifetime"
      true
      (validate_summon_control (summon ~lifetime:15. ~controlled:true ()));
    check
      bool
      "controlled without a lifetime is invalid"
      false
      (validate_summon_control (summon ~controlled:true ()));
    check
      bool
      "uncontrolled without a lifetime"
      true
      (validate_summon_control (summon ~controlled:false ()));
    check bool "in the doorways for a while" true (validate_summon_control (summon ~doorways:true ~lifetime:5. ()));
    check bool "in the doorways for good" false (validate_summon_control (summon ~doorways:true ()));
    check bool "in the doorways and steered" false
      (validate_summon_control (summon ~doorways:true ~controlled:true ~lifetime:5. ()));
    check bool "one of a group" true (validate_summon_control (summon ~max_alive:1 ~group:"sentry" ()));
    check bool "a group nobody counts" false (validate_summon_control (summon ~group:"sentry" ()));
    check bool "a group without a name" false (validate_summon_control (summon ~max_alive:1 ~group:"" ()));
    let shares ?health_share ?damage_share () = validate_summon_control (summon ?health_share ?damage_share ()) in
    check bool "with shares of its summoner" true (shares ~health_share:0.4 ~damage_share:0. ());
    check bool "a share of the Health alone" false (shares ~health_share:0.4 ());
    check bool "a share of the damage alone" false (shares ~damage_share:0.5 ());
    check bool "no Health" false (shares ~health_share:0. ~damage_share:0.5 ());
    check bool "less than no damage" false (shares ~health_share:0.4 ~damage_share:(-0.1) ())
  ;;
end

let summon_control_validation_tests =
  [ ( "validate_summon_control",
      `Quick,
      SummonControlValidationTests.test_validate_summon_control )
  ]
;;

module MoveNodeValidationTests = struct
  let move mode distance duration : Data.Skill_t.skill_action_move_node =
    { skill_action_node_type = `Move; name = "move"; mode; distance; duration }
  ;;

  let test_validate_move_node () =
    check bool "dash" true (validate_move_node (move `Dash 4. 0.25));
    check bool "dash needs a duration" false (validate_move_node (move `Dash 4. 0.));
    check bool "dash needs a length" false (validate_move_node (move `Dash 0. 0.25));
    check bool "blink" true (validate_move_node (move `Blink 8. 0.));
    check bool "blink is instant" false (validate_move_node (move `Blink 8. 0.2));
    check bool "shadow step" true (validate_move_node (move `ShadowStep 1.5 0.));
    check bool "swap" true (validate_move_node (move `Swap 0. 0.));
    check bool "swap takes no distance" false (validate_move_node (move `Swap 2. 0.));
    check bool "retreat" true (validate_move_node (move `Retreat 5. 0.25));
    check bool "retreat needs a duration" false (validate_move_node (move `Retreat 5. 0.));
    check bool "retreat needs a length" false (validate_move_node (move `Retreat 0. 0.25))
  ;;

  let test_validate_charges () =
    check bool "absent" true (validate_charges None);
    check bool "two" true (validate_charges (Some 2));
    check bool "zero" false (validate_charges (Some 0))
  ;;

  let test_validate_ring () =
    check bool "absent" true (validate_ring None);
    check bool "eight" true (validate_ring (Some 8));
    check bool "one is no ring" false (validate_ring (Some 1));
    check bool "too many marks" false (validate_ring (Some 17))
  ;;

  let test_share_if_some () =
    check bool "absent" true (share_if_some None);
    check bool "half" true (share_if_some (Some 0.5));
    check bool "the whole health" true (share_if_some (Some 1.));
    check bool "zero" false (share_if_some (Some 0.));
    check bool "above one" false (share_if_some (Some 1.5))
  ;;
end

module InterruptNodeValidationTests = struct
  let status_on mechanic ?dispel () : Data.Effect_t.status_effect =
    { target_mechanic = mechanic;
      target = `Enemy;
      durations = [];
      scalers = [];
      status = make_entity_reference ~entity_type:`Status ();
      dispel;
      drain = None;
      pulsed = None
    }
  ;;

  let selected : Data.Effect_t.effect_target_mechanic_internal =
    `Selected { mechanic_type = `Selected }
  ;;

  let node on_interrupt : Data.Skill_t.skill_action_interrupt_node =
    { skill_action_node_type = `Interrupt; presentation_roles = None;
      name = "interrupt";
      target_mechanic = selected;
      target = `Enemy;
      on_interrupt
    }
  ;;

  let test_validate_interrupt_node () =
    check bool "a plain interrupt" true (validate_interrupt_node (node None));
    check bool "a status on the interrupted" true
      (validate_interrupt_node (node (Some (status_on selected ()))));
    check bool "a status on an area" false
      (validate_interrupt_node
         (node
            (Some
               (status_on
                  (`Circle { mechanic_type = `Circle; hit_count = 1; radius = 1.; inner = None; floor = None; most_hurt = None; siblings_only = None })
                  ()))));
    check bool "a dispel" false
      (validate_interrupt_node (node (Some (status_on selected ~dispel:true ()))))
  ;;
end

let interrupt_node_validation_tests =
  [ ( "validate_interrupt_node",
      `Quick,
      InterruptNodeValidationTests.test_validate_interrupt_node )
  ]
;;

module ObstacleValidationTests = struct
  let obstacle shape radius half_x half_z : Data.Stage_t.obstacle =
    { kind = `Rock; shape; x = 1.; z = 2.; radius; half_x; half_z; yaw = None; blocks_sight = None; prop = None }
  ;;

  let test_validate_obstacles () =
    check bool "absent" true (validate_obstacles None);
    check bool "circle" true (validate_obstacles (Some [ obstacle `Circle (Some 1.) None None ]));
    check bool "circle needs a radius" false (validate_obstacles (Some [ obstacle `Circle None None None ]));
    check bool "box" true (validate_obstacles (Some [ obstacle `Box None (Some 2.) (Some 0.5) ]));
    check bool "box needs both half extents" false (validate_obstacles (Some [ obstacle `Box None (Some 2.) None ]));
    check bool "one bad obstacle fails the list" false
      (validate_obstacles (Some [ obstacle `Circle (Some 1.) None None; obstacle `Circle (Some 0.) None None ]))
  ;;
end

let obstacle_validation_tests =
  [ "validate_obstacles", `Quick, ObstacleValidationTests.test_validate_obstacles ]
;;

module GateValidationTests = struct
  let gate ?(id = "g") opening : Data.Stage_t.gate =
    { id;
      obstacle =
        { kind = `Wall; shape = `Box; x = 1.; z = 2.; radius = None; half_x = Some 2.; half_z = Some 0.5;
          yaw = None; blocks_sight = None; prop = None };
      opening; open_prop = None; opening_cue = None }
  ;;

  let test_validate_gates () =
    check bool "gate rejects silk" false (validate_opening_cue (Some `SilkPuff));
    check bool "gate rejects bell" false (validate_opening_cue (Some `YardBell));
    check bool "zone rejects break" false (validate_completion_cue (Some `FenceBreak));
    check bool "absent" true (validate_gates None);
    check bool "quest gate" true (validate_gates (Some [ gate `Quest ]));
    check bool "ids are unique" false
      (validate_gates (Some [ gate `Quest; gate `Quest ]));
    check bool "two ids" true
      (validate_gates (Some [ gate `Quest; gate ~id:"h" `Quest ]))
  ;;
end

let gate_validation_tests = [ "validate_gates", `Quick, GateValidationTests.test_validate_gates ]

module GroundValidationTests = struct
  let zone shape radius half_x half_z : Data.Stage_t.ground_zone =
    { span = None; kind = `Water; shape; x = 1.; z = 2.; radius; half_x; half_z; yaw = None; effects = None }
  ;;

  let test_validate_ground_zones () =
    check bool "absent" true (validate_ground_zones None);
    check bool "circle" true (validate_ground_zones (Some [ zone `Circle (Some 1.) None None ]));
    check bool "circle needs a radius" false (validate_ground_zones (Some [ zone `Circle None None None ]));
    check bool "box" true (validate_ground_zones (Some [ zone `Box None (Some 2.) (Some 0.5) ]));
    let box = zone `Box None (Some 2.) (Some 0.5) in
    let river = { box with span = Some (`River "r") } in
    let deck = { box with kind = `Paved; span = Some (`Deck {group="r"; deck_id="d"}) } in
    let bay = { box with kind = `Paved; span = Some (`Bay {group="r"; deck_id="d"; positive=true; negative=true}) } in
    check bool "linked span" true (validate_ground_zones (Some [bay; deck; river]));
    check bool "orphan bay" false (validate_ground_zones (Some [bay; river]));
    check bool "ambiguous deck" false (validate_ground_zones (Some [deck; deck; river]));
    check bool "rotated together" true (validate_ground_zones (Some
      [{deck with yaw = Some 45.}; {bay with yaw = Some 45.}; river]));
    check bool "misaligned bay" false (validate_ground_zones (Some
      [deck; {bay with yaw = Some 45.}; river]));
    check bool "box needs both half extents" false (validate_ground_zones (Some [ zone `Box None (Some 2.) None ]))
  ;;
end

let ground_validation_tests =
  [ "validate_ground_zones", `Quick, GroundValidationTests.test_validate_ground_zones ]
;;


module PresentationValidationTests = struct
  let test_shown_element () =
    check bool "an item with no element" true (validate_shown_element None);
    check bool "fire" true (validate_shown_element (Some `Fire));
    check bool "lightning" true (validate_shown_element (Some `Lightning));
    check bool "physical has no look" false (validate_shown_element (Some `Physical))
  ;;

  let test_layer_id () =
    check bool "family" true (validate_layer_id "body_green");
    check bool "item layer" true (validate_layer_id "chest.strappedleathertunic");
    check bool "empty" false (validate_layer_id "");
    check bool "upper case" false (validate_layer_id "Body");
    check bool "starts with a digit" false (validate_layer_id "1body");
    check bool "path" false (validate_layer_id "a/b");
    check bool "trailing dot" false (validate_layer_id "body.");
    check bool "absent" true (validate_layer_id_if_some None);
    check bool "bad if present" false (validate_layer_id_if_some (Some "Slime"))
  ;;

  let test_presentation () =
    let skill target_type child =
      let base = Test_fixtures.minimal_skill in
      { base with target_type; execution_root = { base.execution_root with child } }
    in
    let bubble roles : Data.Skill_t.skill_action_node_internal =
      `Bubble { skill_action_node_type = `Bubble; name = "field"; radius = 2.; duration = 1.;
                presentation_roles = Some roles }
    in
    let preview = bubble [ `Preview ] in
    let nested = `Requirement { Test_fixtures.minimal_skill.execution_root with child = preview } in
    let group : Data.Skill_t.skill_action_node_internal =
      `Parallel
        { skill_action_node_type = `Parallel;
          name = "group";
          children = [ preview; nested ];
          loop = 1; pick = None }
    in
    let sound at_aim : Data.Skill_t.skill_action_node_internal =
      `Sound { skill_action_node_type = `Sound; name = "land"; at_aim;
               sound = make_entity_reference ~entity_type:`Sound () }
    in
    check bool "a sound at the aimed place" true (validate_skill (skill `Position (sound (Some true))));
    check bool "a skill on the caster aims at no place" false (validate_skill (skill `Self (sound (Some true))));
    check bool "a sound at the caster" true (validate_skill (skill `Self (sound None)));
    check bool "one preview" true (validate_skill (skill `Position nested));
    check bool "nested duplicate" false (validate_skill (skill `Position group));
    check bool "duplicate on one node" false (validate_skill (skill `Position (bubble [ `Preview; `Preview ])));
    check bool "bubble cannot supply reach" false (validate_skill (skill `Position (bubble [ `ReleaseReach ])));
    let status_area radius : Data.Skill_t.skill_action_node_internal =
      `Status
        { skill_action_node_type = `Status; name = "vines"; presentation_roles = Some [ `Preview ]; zone = None; along = None;
          status_effect =
            { target_mechanic = `Circle { mechanic_type = `Circle; radius; hit_count = 1; inner = None; floor = None; most_hurt = None; siblings_only = None }; target = `Enemy;
              durations = []; scalers = []; dispel = None; drain = None; pulsed = None;
              status = { owner = "Octoio"; entity_type = `Status; key = "Root"; version = 1; id = "Octoio:Status:Root:1" }
            }
        }
    in
    check bool "a status shows its area" true (validate_skill (skill `Position (status_area 3.)));
    check bool "a status on a point has none" false (validate_skill (skill `Position (status_area 0.)));
    let zone target_type mechanic =
      validate_skill
        (skill target_type
           (`Status
             { skill_action_node_type = `Status; name = "shelter"; presentation_roles = Some [ `Preview; `ReleaseReach ];
               zone = Some "ground"; along = None;
               status_effect =
                 { target_mechanic = mechanic; target = `Ally; durations = []; scalers = [];
                   status = make_entity_reference ~entity_type:`Status (); dispel = None; drain = None; pulsed = None }
             }))
    in
    let circle = `Circle { Data.Effect_t.mechanic_type = `Circle; radius = 3.; hit_count = 10; inner = None; floor = None; most_hurt = None; siblings_only = None } in
    check bool "a status on the marked ground" true (zone `Position circle);
    check bool "a status on the selected ally draws no ground" false
      (zone `Ally (`Selected { Data.Effect_t.mechanic_type = `Selected }));
    check bool "clamping needs ground" false
      (validate_skill { (skill `Self (bubble [])) with clamp_cursor = Some true })
  ;;

  let test_directional_preview () =
    let open Data.Skill_t in
    let cone : skill_action_node_internal =
      `Interrupt
        { skill_action_node_type = `Interrupt; name = "arc"; target = `Enemy;
          presentation_roles = Some [ `Preview ]; on_interrupt = None;
          target_mechanic = `Cone { mechanic_type = `Cone; radius = 3.; hit_count = 1; angle = 60.; turned = None }
        }
    in
    let circle radius : skill_action_node_internal =
      `Cleanse
        { skill_action_node_type = `Cleanse; name = "field"; target = `Ally;
          target_mechanic = `Circle { mechanic_type = `Circle; radius; hit_count = 1; inner = None; floor = None; most_hurt = None; siblings_only = None }
        }
    in
    let valid children =
      let base = Test_fixtures.minimal_skill in
      let child : skill_action_node_internal =
        `Parallel { skill_action_node_type = `Parallel; name = "group"; children; loop = 1; pick = None }
      in
      validate_skill { base with target_type = `None; execution_root = { base.execution_root with child } }
    in
    check bool "larger circle removes direction" false (valid [ cone; circle 4. ]);
    check bool "first circle wins tie" false (valid [ circle 3.; cone ]);
    check bool "first cone wins tie" true (valid [ cone; circle 3. ])
  ;;

  let test_presentation_keys () =
    let reference entity_type = make_entity_reference ~entity_type () in
    let model ?body_rig ?model_family model_key =
      Data.Character_v.validate_character []
        { Test_fixtures.minimal_character with
          auto_attack = None;
          drop_table = reference `DropTable;
          body_rig;
          model_family;
          model_key
        }
      = None
    in
    let clip fallback_clip =
      Data.Skill_v.validate_skill []
        { Test_fixtures.minimal_skill with icon_reference = reference `Image; fallback_clip }
      = None
    in
    check bool "hero" true (model ~body_rig:`Hero None);
    check bool "fixed family" true (model ~body_rig:`Fixed ~model_family:"hero" None);
    check bool "conflicting rig" false (model ~body_rig:`Hero ~model_family:"wolf" None);
    check bool "variant" true (model (Some "lp-rat-king"));
    check bool "empty model" false (model (Some ""));
    check bool "path" false (model (Some "lp/rat"));
    check bool "clip" true (clip (Some "attack_1h"));
    check bool "empty clip" false (clip (Some ""))
  ;;

  let test_model_family () =
    check bool "plain" true (validate_model_family "wolf");
    check bool "low poly" true (validate_model_family "lp-rat");
    check bool "absent" true (validate_model_family_if_some None);
    check bool "upper case" false (validate_model_family "Wolf");
    check bool "leading dash" false (validate_model_family "-rat");
    check bool "trailing dash" false (validate_model_family "rat-");
    check bool "path" false (validate_model_family "lp/rat");
    check bool "layer ids keep their rule" false (validate_layer_id "lp-rat")
  ;;

  let test_prop_name () =
    check bool "kind" true (validate_prop_name "lamp");
    check bool "key" true (validate_prop_name "NTree3");
    check bool "id" true (validate_prop_name "Octoio:Model:NTree3:1");
    check bool "empty" false (validate_prop_name "");
    check bool "space" false (validate_prop_name "street lamp");
    check bool "path" false (validate_prop_name "../x");
    check bool "absent" true (validate_prop_name_if_some None)
  ;;

  let test_model_keys () =
    check bool "absent" true (validate_model_keys_if_some None);
    check bool "keys" true (validate_model_keys_if_some (Some [ "SDCocoonSeated"; "SDCocoonMound" ]));
    check bool "none listed" false (validate_model_keys_if_some (Some []));
    check bool "bad key" false (validate_model_keys_if_some (Some [ "SDCocoonSeated"; "" ]))
  ;;

  let stage_prop ?(x = 1.) ?scale prop : Data.Stage_t.stage_prop =
    { prop; x; z = 2.; yaw = None; scale }
  ;;

  let test_animation_keys () =
    let valid animations =
      let node : Data.Skill_t.skill_action_animation_node =
        { skill_action_node_type = `Animation;
          name = "Swing";
          show_progress = false;
          duration = 1.;
          animations
        }
      in
      Data.Skill_v.validate_skill_action_animation_node [] node = None
    in
    check bool "ordered clip keys" true (valid [ "DaggerHumanoidAttack0"; "DaggerHumanoidAttack1" ]);
    check bool "empty key" false (valid [ "DaggerHumanoidAttack0"; "" ]);
    check bool "missing keys" false (valid [])
  ;;

  let test_stage_props () =
    check bool "absent" true (validate_stage_props None);
    check bool "props" true (validate_stage_props (Some [ stage_prop "fence"; stage_prop ~scale:1.5 "lamp" ]));
    check bool "non finite position" false (validate_stage_props (Some [ stage_prop ~x:Float.nan "fence" ]));
    check bool "scale in range" true (validate_prop_scale (Some 2.));
    check bool "scale too small" false (validate_prop_scale (Some 0.01));
    check bool "scale too big" false (validate_prop_scale (Some 50.))
  ;;

  (* A character's carried prop keeps the decor's prop name and scale rules, a finite place, and finite discs of
     positive radius when it has a body (fey-rs #589) *)
  let test_carried_prop () =
    let json =
      Data.Character_j.string_of_character Test_fixtures.minimal_character
      |> Yojson.Safe.from_string
      |> (function
            | `Assoc fields ->
              `Assoc
                (("carried_prop", Yojson.Safe.from_string {|{"prop":"VCart","x":0,"z":1.5,"yaw":180,"bodies":[{"x":0,"z":-0.95,"radius":0.5},{"x":0,"z":-1.2,"radius":0.5}]}|})
                 :: fields)
            | j -> j)
      |> Yojson.Safe.to_string
    in
    let parsed = Data.Character_j.character_of_string json in
    check bool "parses" true
      (parsed.carried_prop
       = Some
           { prop = "VCart"; x = 0.; z = 1.5; yaw = Some 180.; scale = None;
             bodies = Some [ { x = 0.; z = -0.95; radius = 0.5 }; { x = 0.; z = -1.2; radius = 0.5 } ] });
    let valid p = Data.Character_v.validate_carried_prop [] p = None && validate_carried_prop (Some p) in
    let cart ?(x = 1.) ?scale ?bodies prop : Data.Character_t.carried_prop =
      { prop; x; z = 2.; yaw = None; scale; bodies }
    in
    let disc ?(x = 0.) ?(z = -1.) radius : Data.Character_t.carried_body = { x; z; radius } in
    check bool "absent" true (validate_carried_prop None);
    check bool "cart" true (Option.fold ~none:false ~some:valid parsed.carried_prop);
    check bool "bad prop name" false (valid (cart "hand cart"));
    check bool "bad scale" false (valid (cart ~scale:50. "VCart"));
    check bool "non finite place" false (valid (cart ~x:Float.nan "VCart"));
    check bool "an empty body" true (valid (cart ~bodies:[] "VCart"));
    check bool "two discs" true (valid (cart ~bodies:[ disc 0.5; disc ~z:(-1.5) 0.5 ] "VCart"));
    check bool "a disc of no radius" false (valid (cart ~bodies:[ disc 0.5; disc 0. ] "VCart"));
    check bool "a non finite radius" false (valid (cart ~bodies:[ disc Float.infinity ] "VCart"));
    check bool "a non finite disc place" false (valid (cart ~bodies:[ disc ~x:Float.nan 0.5 ] "VCart"));
    check bool "a non finite disc depth" false (valid (cart ~bodies:[ disc ~z:Float.infinity 0.5 ] "VCart"))
  ;;

  let test_weapon_class_categories () =
    check bool "one" true (validate_weapon_class_categories [ `Bow ]);
    check bool "two" true (validate_weapon_class_categories [ `OneHandSword; `OneHandAxe ]);
    check bool "none" false (validate_weapon_class_categories []);
    check bool "twice" false (validate_weapon_class_categories [ `Bow; `Bow ])
  ;;

  let test_weapon_off_hands () =
    let weapon hand off_hands = { Test_fixtures.minimal_weapon with hand; off_hands } in
    check bool "main hand, shield" true (validate_weapon_off_hands (weapon `MainHand [ `Shield ]));
    check bool "main hand, both" true (validate_weapon_off_hands (weapon `MainHand [ `Shield; `Focus ]));
    check bool "main hand, none" true (validate_weapon_off_hands (weapon `MainHand []));
    check bool "off-hand weapon, none" true (validate_weapon_off_hands (weapon `OffHand []));
    check bool "off-hand weapon lists one" false (validate_weapon_off_hands (weapon `OffHand [ `Shield ]));
    check bool "two-hander lists one" false (validate_weapon_off_hands (weapon `TwoHand [ `Focus ]));
    check bool "a sword is no off-hand" false (validate_weapon_off_hands (weapon `MainHand [ `OneHandSword ]));
    check bool "twice" false (validate_weapon_off_hands (weapon `MainHand [ `Shield; `Shield ]))
  ;;
end

let presentation_validation_tests =
  [ "validate_layer_id", `Quick, PresentationValidationTests.test_layer_id;
    "validate_shown_element", `Quick, PresentationValidationTests.test_shown_element;
    "directional preview", `Quick, PresentationValidationTests.test_directional_preview;
    "presentation sources", `Quick, PresentationValidationTests.test_presentation;
    "presentation keys", `Quick, PresentationValidationTests.test_presentation_keys;
    "validate_model_family", `Quick, PresentationValidationTests.test_model_family;
    "validate_prop_name", `Quick, PresentationValidationTests.test_prop_name;
    "validate_model_keys", `Quick, PresentationValidationTests.test_model_keys;
    "validate_animation_keys", `Quick, PresentationValidationTests.test_animation_keys;
    "validate_stage_props", `Quick, PresentationValidationTests.test_stage_props;
    "carried_prop", `Quick, PresentationValidationTests.test_carried_prop;
    "validate_weapon_class_categories", `Quick, PresentationValidationTests.test_weapon_class_categories;
    "validate_weapon_off_hands", `Quick, PresentationValidationTests.test_weapon_off_hands
  ]
;;

let move_node_validation_tests =
  [ "validate_move_node", `Quick, MoveNodeValidationTests.test_validate_move_node;
    "validate_charges", `Quick, MoveNodeValidationTests.test_validate_charges;
    "validate_ring", `Quick, MoveNodeValidationTests.test_validate_ring;
    "share_if_some", `Quick, MoveNodeValidationTests.test_share_if_some
  ]
;;

module ProjectileKindValidationTests = struct
  let model : Data.Projectile_t.projectile_model =
    { model_type = `Pebble }
  ;;

  let straight ~lifetime ~speed ~max_range : Data.Projectile_t.projectile_straight =
    { metadata = { Data.Common_t.title = "t"; description = "d" };
      projectile_type = `Straight;
      model;
      lifetime;
      spawn_offset = make_vector3 0. 0. 0.;
      max_hit_count = 1;
      extra_hits_from_levels = [];
      pair_shock = None;
      on_impact = [];
      on_end = [];
      vfx = None;
      speed;
      max_range;
      radius = 0.3
    }
  ;;

  let arc ~lifetime ~flight_time : Data.Projectile_t.projectile_arc =
    { metadata = { Data.Common_t.title = "t"; description = "d" };
      projectile_type = `Arc;
      model;
      lifetime;
      spawn_offset = make_vector3 0. 0. 0.;
      max_hit_count = 4;
      on_impact = [];
      on_end = [];
      vfx = None;
      flight_time;
      max_range = 12.;
      radius = 2.;
      arc_height = 3.;
      land_sound = None
    }
  ;;

  let beam ?angle ~on_end () : Data.Projectile_t.projectile_beam =
    { metadata = { Data.Common_t.title = "t"; description = "d" };
      projectile_type = `Beam;
      model;
      spawn_offset = make_vector3 0. 0. 0.;
      max_hit_count = 1;
      on_impact = [];
      on_end;
      vfx = None;
      range = 10.;
      width = 0.8;
      angle;
      melts = None
    }
  ;;

  (* A beam never ends by itself (its channel ends it): nodes at its end would never run *)
  let test_beam_has_no_end () =
    let status : Data.Projectile_t.projectile_impact_internal =
      `Status
        { impact_type = `Status;
          status_effect =
            { target_mechanic = `Self { mechanic_type = `Self };
              target = `Any;
              durations = [];
              scalers = [];
              status = make_entity_reference ~entity_type:`Status ();
              dispel = Some true;
              drain = None;
              pulsed = None
            }
        }
    in
    check bool "a beam with nothing at its end" true (validate_projectile_beam (beam ~on_end:[] ()));
    check bool "a cone" true (Data.Projectile_v.validate_projectile_beam [] (beam ~angle:60. ~on_end:[] ()) = None);
    check bool "a cone of no width" false (Data.Projectile_v.validate_projectile_beam [] (beam ~angle:0. ~on_end:[] ()) = None);
    check bool "a cone melts nothing" false (validate_projectile_beam { (beam ~angle:60. ~on_end:[] ()) with melts = Some true });
    check bool "a beam with nodes at its end" false (validate_projectile_beam (beam ~on_end:[ status ] ()))
  ;;

  (* A ring closes in: it starts farther out than it ends *)
  let test_closing_ring () =
    let ring from until gap : Data.Projectile_t.projectile_closing =
      { metadata = { Data.Common_t.title = "t"; description = "d" };
        projectile_type = `Closing;
        model;
        spawn_offset = make_vector3 0. 0. 0.;
        max_hit_count = 1;
        on_impact = [];
        vfx = None;
        from;
        until;
        width = 1.;
        gap;
        melts = Some true
      }
    in
    let valid p = Data.Projectile_v.validate_projectile_closing [] p = None in
    check bool "a ring that closes" true (valid (ring 17. 2.5 45.));
    check bool "a ring that opens" false (valid (ring 2.5 17. 45.));
    check bool "a ring without a gap" false (valid (ring 17. 2.5 0.))
  ;;

  let test_kinds () =
    let shot = straight ~lifetime:1.5 ~speed:20. ~max_range:18. in
    let valid levels = validate_projectile_straight { shot with extra_hits_from_levels = levels } in
    check bool "increasing levels" true (valid [ 1; 3 ]);
    check bool "decreasing levels" false (valid [ 5; 3 ]);
    check bool "duplicate levels" false (valid [ 3; 3 ]);
    check bool "level zero" false (valid [ 0 ]);
    check bool "skillshot covers its range in time" true
      (validate_projectile_straight (straight ~lifetime:1.5 ~speed:20. ~max_range:18.));
    check bool "skillshot too slow for its range" false
      (validate_projectile_straight (straight ~lifetime:0.5 ~speed:20. ~max_range:18.));
    check bool "lob lands in time" true
      (validate_projectile_arc (arc ~lifetime:2. ~flight_time:1.));
    check bool "lob outlives its lifetime" false
      (validate_projectile_arc (arc ~lifetime:1. ~flight_time:1.5))
  ;;

  (* fey-rs H204 of #565: a homing shot sets its own collision size, as a skillshot does *)
  let test_homing_radius () =
    let valid radius =
      Data.Projectile_v.validate_projectile_homing [] { Test_fixtures.minimal_projectile_homing with radius } = None
    in
    check bool "a quarter metre" true (valid 0.25);
    check bool "a large orb" true (valid 0.5);
    check bool "no size" false (valid 0.);
    check bool "too small to meet a body" false (valid 0.01)
  ;;
end

let projectile_kind_validation_tests =
  [ "validate_projectile_kinds", `Quick, ProjectileKindValidationTests.test_kinds;
    "a homing shot has its own radius", `Quick, ProjectileKindValidationTests.test_homing_radius;
    "a beam has no end", `Quick, ProjectileKindValidationTests.test_beam_has_no_end;
    "a closing ring", `Quick, ProjectileKindValidationTests.test_closing_ring
  ]
;;

module ChannelValidationTests = struct
  let channel ?(pulse_interval = 0.5) ?(pulse_cost = 1) ?(turn_rate = 120.) ?duration ?walk_speed () : Data.Skill_t.skill_channel =
    { track_target = None; pulse_interval; pulse_cost; turn_rate; duration; hold_animation = None; end_animation = None; hold_sound = None; turns = None; walk_speed; held = None }
  ;;

  let valid c = Data.Skill_v.validate_skill_channel [] c = None

  let test_bounds () =
    check bool "the first values" true (valid (channel ()));
    check bool "walked at a share of the speed" true (valid (channel ~walk_speed:0.4 ()));
    check bool "walked at no speed" false (valid (channel ~walk_speed:0. ()));
    check bool "walked faster than free" false (valid (channel ~walk_speed:1.5 ()));
    check bool "a fixed beam" true (valid (channel ~turn_rate:0. ()));
    check bool "no pulse cost: nothing would end it" false (valid (channel ~pulse_cost:0 ()));
    check bool "no pulse cost, but a duration" true (valid (channel ~pulse_cost:0 ~duration:6. ()));
    check bool "a duration of nothing" false (valid (channel ~duration:0. ()));
    check bool "a pulse faster than a tenth of a second" false (valid (channel ~pulse_interval:0.05 ()));
    check bool "a negative turn rate" false (valid (channel ~turn_rate:(-1.) ()))
  ;;

  let test_skill () =
    let skill target_type walk_while_casting : Data.Skill_t.skill =
      { Test_fixtures.minimal_skill with
        target_type;
        walk_while_casting;
        channel = Some (channel ())
      }
    in
    (* A blow that lands 0.9 s after the start of its cast, beside a longer clip. *)
    let blow : Data.Skill_t.skill_action_node_internal list =
      [ `Animation
          { skill_action_node_type = `Animation;
            name = "swing";
            show_progress = false;
            duration = 1.7;
            animations = [ "Swing" ]
          };
        `Sequence
          { skill_action_node_type = `Sequence;
            name = "land";
            loop = 1;
            children =
              [ `Delay { skill_action_node_type = `Delay; name = "wait"; delay = 0.9 };
                `Move
                  { skill_action_node_type = `Move;
                    name = "step";
                    mode = `Blink;
                    distance = 1.;
                    duration = 0.
                  }
              ]
          }
      ]
    in
    let charge ?(strike = 0.3) ?(children = blow) pairs =
      let stages = List.map (fun (after, power) -> { Data.Skill_t.after; power }) pairs in
      let base = Test_fixtures.minimal_skill in
      { base with
        charge = Some { strike; stages; overhold = { every = 0.5; health = 0.05 }; auto_release_secs = 5.0 };
        execution_root =
          { base.execution_root with
            child =
              `Parallel
                { skill_action_node_type = `Parallel; name = "root"; loop = 1; children; pick = None }
          }
      }
    in
    let two = [ 0.6, 1.5; 1.2, 2.2 ] in
    check bool "a strike inside the time to the hit" true (validate_skill (charge ~strike:0.89 two));
    check bool "a strike as long as the time to the hit" false (validate_skill (charge ~strike:0.9 two));
    check bool "no strike" false (validate_skill (charge ~strike:0. two));
    check bool "a charge that does nothing" false (validate_skill (charge ~children:[] two));
    check bool "ordered charge stages" true (validate_skill (charge [ 0.6, 1.5; 1.2, 2.2 ]));
    check bool "tap power" false (validate_skill (charge [ 0.6, 1. ]));
    check bool "below tap" false (validate_skill (charge [ 0.6, 0.9 ]));
    check bool "equal power" false (validate_skill (charge [ 0.6, 1.5; 1.2, 1.5 ]));
    check bool "decreasing power" false (validate_skill (charge [ 0.6, 1.5; 1.2, 1.4 ]));
    check bool "empty charge" false (validate_skill (charge []));
    check bool "duplicate charge thresholds" false (validate_skill (charge [ 0.6, 1.5; 0.6, 2.2 ]));
    check bool "reversed charge thresholds" false (validate_skill (charge [ 1.2, 1.5; 0.6, 2.2 ]));
    check bool "an aimed channel" true (validate_skill (skill `None None));
    check bool "a channel on a target" false (validate_skill (skill `Enemy None));
    check bool "a channel that walks" false (validate_skill (skill `None (Some true)))
  ;;
end

(* fey-rs #1064: a cast breaks at a share of the caster's Health lost; 0 = at any loss *)
let test_breaks_at () =
  let read share =
    let json = Data.Skill_j.string_of_skill { Test_fixtures.minimal_skill with breaks_at = share } in
    Data.Skill_v.validate_skill [] (Data.Skill_j.skill_of_string json) = None
  in
  let inclusive breaks_at =
    let s = { Test_fixtures.minimal_skill with breaks_at; breaks_on_equal = Some true } in
    Data.Skill_v.validate_skill [] s = None
  in
  check bool "inclusive needs a threshold" false (inclusive None);
  check bool "inclusive threshold" true (inclusive (Some 0.06));
  List.iter (fun share -> check bool "a share below one" true (read share)) [ None; Some 0.; Some 0.06 ];
  List.iter (fun share -> check bool "no share" false (read share)) [ Some 1.; Some (-0.1) ]
;;

(* fey-rs #1064: when a skill pulls is known from the skill alone, and it pulls once *)
let test_a_pull_is_foreseen () =
  let open Data.Skill_t in
  let pull : skill_action_node_internal =
    `Pull { skill_action_node_type = `Pull; name = "pull"; radius = 9.; speed = 0.45; duration = 2. }
  in
  let sequence ?(loop = 1) children : skill_action_node_internal =
    `Sequence { skill_action_node_type = `Sequence; name = "steps"; children; loop }
  in
  let parallel pick children : skill_action_node_internal =
    `Parallel { skill_action_node_type = `Parallel; name = "group"; children; loop = 1; pick }
  in
  let valid child =
    let base = Test_fixtures.minimal_skill in
    validate_skill { base with execution_root = { base.execution_root with child } }
  in
  check bool "a pull" true (valid pull);
  check bool "in a group of a sequence" true (valid (sequence [ parallel None [ pull ] ]));
  check bool "two of them" false (valid (sequence [ pull; pull ]));
  check bool "in a loop" false (valid (sequence ~loop:2 [ pull ]));
  check bool "drawn" false (valid (parallel (Some `Random) [ pull ]));
  check bool "under a requirement" false
    (valid (`Requirement { Test_fixtures.minimal_skill.execution_root with child = pull }))
;;

let channel_validation_tests =
  [ "a cast that breaks at a loss of Health", `Quick, test_breaks_at;
    "a pull is foreseen", `Quick, test_a_pull_is_foreseen;
    "channel bounds", `Quick, ChannelValidationTests.test_bounds;
    "channel skill", `Quick, ChannelValidationTests.test_skill
  ]
;;

module StatusDispelValidationTests = struct
  let effect ?dispel ~durations ~scalers () : Data.Effect_t.status_effect =
    { target_mechanic = `Self { mechanic_type = `Self };
      target = `Any;
      durations;
      scalers;
      status = make_entity_reference ~entity_type:`Status ();
      dispel;
      drain = None;
      pulsed = None
    }
  ;;

  let test_validate_status_effect () =
    let timed : Data.Effect_t.status_duration = { duration = `Chrono; value = 2. } in
    let scaler : Data.Effect_t.effect_scaling =
      { base = 1.; scaling = make_float_range 1. 1.; stat = `Armor }
    in
    check
      bool
      "plain status with duration and scaler"
      true
      (validate_status_effect (effect ~durations:[ timed ] ~scalers:[ scaler ] ()));
    check
      bool
      "dispel with nothing else"
      true
      (validate_status_effect (effect ~dispel:true ~durations:[] ~scalers:[] ()));
    check
      bool
      "dispel with a duration is invalid"
      false
      (validate_status_effect (effect ~dispel:true ~durations:[ timed ] ~scalers:[] ()));
    check
      bool
      "dispel with a scaler is invalid"
      false
      (validate_status_effect (effect ~dispel:true ~durations:[] ~scalers:[ scaler ] ()))
  ;;
end

let status_dispel_validation_tests =
  [ ( "validate_status_effect",
      `Quick,
      StatusDispelValidationTests.test_validate_status_effect )
  ]
;;

module ReviveHitValidationTests = struct
  let scaler base : Data.Effect_t.effect_scaling =
    { base; scaling = make_float_range 0. 0.; stat = `AbilityPower }
  ;;

  let selected : Data.Effect_t.effect_target_mechanic_internal =
    `Selected { mechanic_type = `Selected }
  ;;

  let effect
    ?(hit_type = `Revive)
    ?(target = `Ally)
    ?(mechanic = selected)
    ?school
    ?execute
    ?from_behind
    ?knockback
    ?pull
    ?hook
    ?gather
    ?mana_on_hit
    ?drain
    ?trigger_share
    scalers
    : Data.Effect_t.hit_effect
    =
    { hit_type;
      scalers;
      target_mechanic = mechanic;
      target;
      hit_sound = make_entity_reference ~entity_type:`Sound ();
      can_crit = false;
      can_miss = false;
      school;
      execute;
      from_behind;
      knockback;
      pull;
      hook;
      gather;
      mana_on_hit;
      drain;
      drain_to_summoner = None;
      kind = None;
      trigger_share
    }
  ;;

  let test_validate_hit_effect () =
    check bool "a revive of the selected ally" true (validate_hit_effect (effect [ scaler 50. ]));
    check bool "a full revive" true (validate_hit_effect (effect [ scaler 100. ]));
    check bool "no scaler" false (validate_hit_effect (effect []));
    check bool "zero percent" false (validate_hit_effect (effect [ scaler 0. ]));
    check bool "over a hundred percent" false (validate_hit_effect (effect [ scaler 120. ]));
    check bool "two scalers" false (validate_hit_effect (effect [ scaler 20.; scaler 20. ]));
    check bool "an enemy target" false (validate_hit_effect (effect ~target:`Enemy [ scaler 50. ]));
    check
      bool
      "an area"
      false
      (validate_hit_effect
         (effect
            ~mechanic:(`Circle { mechanic_type = `Circle; hit_count = 1; radius = 1.; inner = None; floor = None; most_hurt = None; siblings_only = None })
            [ scaler 50. ]));
    check
      bool
      "other hits are not restricted"
      true
      (validate_hit_effect (effect ~hit_type:`Heal ~target:`Any []));
    check
      bool
      "a damage school"
      true
      (validate_hit_effect (effect ~hit_type:`Damage ~target:`Enemy ~school:`Magical []));
    check
      bool
      "a heal school"
      true
      (validate_hit_effect (effect ~hit_type:`Heal ~target:`Any ~school:`Physical []));
    check
      bool
      "a threat school is an error"
      false
      (validate_hit_effect (effect ~hit_type:`Threat ~target:`Enemy ~school:`Physical []));
    check
      bool
      "a revive school is an error"
      false
      (validate_hit_effect (effect ~school:`Magical [ scaler 50. ]))
  ;;

  let bonus below factor : Data.Effect_t.execute_bonus = { below; factor }

  let test_execute_and_knockback () =
    let damage = effect ~hit_type:`Damage ~target:`Enemy in
    check bool "an execute bonus on a damage hit" true
      (validate_hit_effect (damage ~execute:(bonus 0.3 2.) [ scaler 5. ]));
    check bool "a knockback on a damage hit" true
      (validate_hit_effect (damage ~knockback:2.5 [ scaler 5. ]));
    check bool "no knockback distance" false
      (validate_hit_effect (damage ~knockback:0. [ scaler 5. ]));
    check bool "a negative knockback (a pull)" false
      (validate_hit_effect (damage ~knockback:(-1.) [ scaler 5. ]));
    check bool "an execute on a heal" false
      (validate_hit_effect
         (effect ~hit_type:`Heal ~target:`Ally ~execute:(bonus 0.3 2.) [ scaler 5. ]));
    check bool "a knockback on a threat hit" false
      (validate_hit_effect (effect ~hit_type:`Threat ~target:`Enemy ~knockback:1. []));
    check bool "a knockback on a revive" false
      (validate_hit_effect (effect ~knockback:1. [ scaler 50. ]))
  ;;

  let test_mana_on_hit () =
    let damage = effect ~hit_type:`Damage ~target:`Enemy in
    check bool "mana on a damage hit" true
      (validate_hit_effect (damage ~mana_on_hit:2. [ scaler 5. ]));
    check bool "no mana" false
      (validate_hit_effect (damage ~mana_on_hit:0. [ scaler 5. ]));
    check bool "mana on a heal" false
      (validate_hit_effect (effect ~hit_type:`Heal ~target:`Ally ~mana_on_hit:1. [ scaler 5. ]))
  ;;

  let test_drain () =
    let damage = effect ~hit_type:`Damage ~target:`Enemy in
    check bool "a drain on a damage hit" true (validate_hit_effect (damage ~drain:1. [ scaler 5. ]));
    let to_summoner = Some true in
    check bool "a drain for the summoner" true (validate_hit_effect { (damage ~drain:1. [ scaler 5. ]) with drain_to_summoner = to_summoner });
    check bool "nothing drained for the summoner" false (validate_hit_effect { (damage [ scaler 5. ]) with drain_to_summoner = to_summoner });
    check bool "the most drain" true (validate_hit_effect (damage ~drain:5. [ scaler 5. ]));
    check bool "no drain" false (validate_hit_effect (damage ~drain:0. [ scaler 5. ]));
    check bool "a drain above five" false (validate_hit_effect (damage ~drain:5.5 [ scaler 5. ]));
    check bool "a drain on a heal" false
      (validate_hit_effect (effect ~hit_type:`Heal ~target:`Ally ~drain:1. [ scaler 5. ]))
  ;;

  let test_from_behind () =
    let damage = effect ~hit_type:`Damage ~target:`Enemy in
    check bool "a bonus from behind on a damage hit" true (validate_hit_effect (damage ~from_behind:2.5 [ scaler 5. ]));
    check bool "the least bonus from behind" true (validate_hit_effect (damage ~from_behind:1. [ scaler 5. ]));
    check bool "the most bonus from behind" true (validate_hit_effect (damage ~from_behind:5. [ scaler 5. ]));
    check bool "a bonus from behind below one" false (validate_hit_effect (damage ~from_behind:0.9 [ scaler 5. ]));
    check bool "a bonus from behind above five" false (validate_hit_effect (damage ~from_behind:5.5 [ scaler 5. ]));
    check bool "a bonus from behind on a heal" false
      (validate_hit_effect (effect ~hit_type:`Heal ~target:`Ally ~from_behind:2. [ scaler 5. ]))
  ;;

  let test_trigger_share () =
    let damage = effect ~hit_type:`Damage ~target:`Enemy in
    check bool "a share on a damage hit" true (validate_hit_effect (damage ~trigger_share:0.1 []));
    check bool "a share on a heal" true
      (validate_hit_effect (effect ~hit_type:`Heal ~target:`Ally ~trigger_share:0.5 []));
    check bool "a share of two" true (validate_hit_effect (damage ~trigger_share:2. []));
    check bool "no share" false (validate_hit_effect (damage ~trigger_share:0. []));
    check bool "over two" false (validate_hit_effect (damage ~trigger_share:2.5 []));
    check bool "a share on mana" false
      (validate_hit_effect (effect ~hit_type:`Mana ~target:`Ally ~trigger_share:0.1 []));
    check bool "a share on a revive" false
      (validate_hit_effect (effect ~trigger_share:0.1 [ scaler 50. ]))
  ;;

  (* The same hit, with a share, inside a trigger's effect and in a skill's Hit node *)
  let share_hit =
    {|{"hit_type": "Damage", "scalers": [], "target_mechanic": {"type": "Selected"}, "target": "Enemy",
       "hit_sound": {"id": "Octoio:Sound:HitGeneral:1", "owner": "Octoio", "type": "Sound", "key": "HitGeneral",
                     "version": 1},
       "can_crit": false, "can_miss": false, "trigger_share": 0.1}|}
  ;;

  let test_a_share_inside_a_trigger_is_accepted () =
    let effect = Data.Trigger_j.trigger_effect_of_string ({|{"hit": |} ^ share_hit ^ "}") in
    check bool "a trigger's hit with a share" true (Data.Trigger_v.validate_trigger_effect [] effect = None)
  ;;

  let test_a_share_that_can_crit_is_rejected () =
    let crit = Str.global_replace (Str.regexp_string {|"can_crit": false|}) {|"can_crit": true|} share_hit in
    let effect = Data.Trigger_j.trigger_effect_of_string ({|{"hit": |} ^ crit ^ "}") in
    check bool "a trigger's hit with a share that can crit" false
      (Data.Trigger_v.validate_trigger_effect [] effect = None)
  ;;

  let test_a_share_outside_a_trigger_is_rejected () =
    let node =
      Data.Skill_j.skill_action_hit_effect_node_of_string
        ({|{"type": "Hit", "name": "Hit", "hit_effect": |} ^ share_hit ^ "}")
    in
    check bool "a skill's Hit node with a share" false
      (Data.Skill_v.validate_skill_action_hit_effect_node [] node = None);
    let impact =
      Data.Projectile_j.projectile_impact_hit_of_string ({|{"type": "Hit", "hit_effect": |} ^ share_hit ^ "}")
    in
    check bool "a projectile's hit with a share" false
      (Data.Projectile_v.validate_projectile_impact_hit [] impact = None)
  ;;

  let test_pull () =
    let damage = effect ~hit_type:`Damage ~target:`Enemy in
    check bool "a pull on a damage hit" true
      (validate_hit_effect (damage ~pull:3. [ scaler 5. ]));
    check bool "no pull distance" false
      (validate_hit_effect (damage ~pull:0. [ scaler 5. ]));
    check bool "a negative pull" false
      (validate_hit_effect (damage ~pull:(-1.) [ scaler 5. ]));
    check bool "a pull and a knockback" false
      (validate_hit_effect (damage ~pull:3. ~knockback:2. [ scaler 5. ]));
    check bool "a pull on a heal" false
      (validate_hit_effect (effect ~hit_type:`Heal ~target:`Ally ~pull:3. [ scaler 5. ]));
    check bool "a pull on a revive" false
      (validate_hit_effect (effect ~pull:3. [ scaler 50. ]))
  ;;

  let test_hook () =
    let damage = effect ~hit_type:`Damage ~target:`Enemy in
    check bool "a hook on a damage hit" true (validate_hit_effect (damage ~hook:12. [ scaler 5. ]));
    check bool "no hook distance" false (validate_hit_effect (damage ~hook:0. [ scaler 5. ]));
    check bool "a hook and a pull" false (validate_hit_effect (damage ~hook:12. ~pull:3. [ scaler 5. ]));
    check bool "a hook and a knockback" false
      (validate_hit_effect (damage ~hook:12. ~knockback:2. [ scaler 5. ]));
    check bool "a hook on a heal" false
      (validate_hit_effect (effect ~hit_type:`Heal ~target:`Ally ~hook:3. [ scaler 5. ]))
  ;;

  let circle : Data.Effect_t.effect_target_mechanic_internal =
    `Circle { mechanic_type = `Circle; hit_count = 9; radius = 4.; inner = None; floor = None; most_hurt = None; siblings_only = None }
  ;;

  let test_gather () =
    let damage = effect ~hit_type:`Damage ~target:`Enemy in
    check bool "a circle gathers" true (validate_hit_effect (damage ~mechanic:circle ~gather:4. [ scaler 5. ]));
    check bool "no gather distance" false (validate_hit_effect (damage ~mechanic:circle ~gather:0. [ scaler 5. ]));
    check bool "a selected target has no middle" false (validate_hit_effect (damage ~gather:4. [ scaler 5. ]));
    check bool "a gather and a pull" false
      (validate_hit_effect (damage ~mechanic:circle ~gather:4. ~pull:3. [ scaler 5. ]));
    check bool "a gather on a heal" false
      (validate_hit_effect (effect ~hit_type:`Heal ~mechanic:circle ~gather:3. [ scaler 5. ]))
  ;;

  (* fey-rs#902: what a trap does happens at its place, without the body of its owner *)
  let test_trap () =
    let open Data.Skill_t in
    let hit ?along mechanic : skill_action_node_internal =
      `Hit
        { combo_summary = None; presentation_roles = None; strike_cue = None; zone = None; subdued_impact = None;
          skill_action_node_type = `Hit; name = "burst"; along; once = None;
          hit_effect = effect ~hit_type:`Damage ~target:`Enemy ~mechanic [ scaler 5. ]
        }
    in
    let trap child : skill_action_trap_node =
      { skill_action_node_type = `Trap; name = "trap"; model = "jar"; flight = 0.5; arm = 1.; lifetime = 60.;
        radius = 0.8; set_off_by = `Enemy; child }
    in
    let delay : skill_action_node_internal = `Delay { skill_action_node_type = `Delay; name = "wait"; delay = 1. } in
    let sequence children : skill_action_node_internal =
      `Sequence { skill_action_node_type = `Sequence; name = "all"; children; loop = 1 }
    in
    let animation : skill_action_node_internal =
      `Animation
        { skill_action_node_type = `Animation; name = "wave"; show_progress = false; duration = 1.; animations = [ "A" ] }
    in
    let cone : Data.Effect_t.effect_target_mechanic_internal =
      `Cone { mechanic_type = `Cone; hit_count = 1; radius = 3.; angle = 60.; turned = None }
    in
    let ok child = validate_trap_node (trap child) in
    check bool "a circle" true (ok (hit circle));
    check bool "circles in a row" true (ok (sequence [ hit circle; hit circle ]));
    check bool "a circle after a while" true (ok (sequence [ delay; hit circle ]));
    check bool "a hit on the selected target" false (ok (hit selected));
    check bool "a cone starts at the caster" false (ok (hit cone));
    check bool "a hit along the aim" false (ok (hit ~along:2. circle));
    check bool "a cast time" false (ok (sequence [ animation; hit circle ]));
    check bool "a trap in a trap" false (ok (`Trap (trap (hit circle))));
    let skill target_type : skill =
      let base = Test_fixtures.minimal_skill in
      { base with target_type; execution_root = { base.execution_root with child = `Trap (trap (hit circle)) } }
    in
    check bool "thrown at the ground" true (validate_skill (skill `Position));
    check bool "thrown at an enemy" false (validate_skill (skill `Enemy));
    let held : Data.Vfx_t.skill_vfx =
      { triggered_release = None; show_all_links = None; element = None; cast = None; release = None; impact = None;
        area = None; held = Some "frost/held"; called = None }
    in
    check bool "an effect on the held" true (validate_skill { (skill `Position) with vfx = Some held });
    let does child : skill =
      let base = Test_fixtures.minimal_skill in
      { base with vfx = Some held; execution_root = { base.execution_root with child } }
    in
    check bool "held by a blow" false (validate_skill (does (hit circle)));
    check bool "held by nothing" false (validate_skill { Test_fixtures.minimal_skill with vfx = Some held });
    (* A projectile's own file says what status it brings (Slimy Drag, fey-rs#1094) *)
    let launch : Data.Skill_t.skill_action_projectile_node =
      { skill_action_node_type = `Projectile; presentation_roles = None; name = "Shot";
        projectile = { Test_fixtures.minimal_entity_reference with entity_type = `Projectile; key = "Shot"; id = "ownr:Projectile:Shot:1" };
        spawn_position =
          { position_type = `Character; position = Test_fixtures.minimal_vector3; offset = Test_fixtures.minimal_vector3 };
        direction = Test_fixtures.minimal_vector3;
        ring = None; scatter = None }
    in
    check bool "held by what a shot puts on it" true (validate_skill (does (`Projectile launch)));
    let puts_a_status : skill =
      let base = Test_fixtures.minimal_skill in
      let status_effect : Data.Effect_t.status_effect =
        { target_mechanic = `Selected { mechanic_type = `Selected };
          target = `Enemy;
          durations = [];
          scalers = [];
          status = Test_fixtures.minimal_ref `Status "Status";
          dispel = None;
          drain = None;
          pulsed = None
        }
      in
      let child =
        `Status
          { Data.Skill_t.presentation_roles = None;
            zone = None;
            skill_action_node_type = `Status;
            name = "status";
            status_effect;
            along = None
          }
      in
      { base with vfx = Some held; execution_root = { base.execution_root with child } }
    in
    check bool "on whom the skill puts its status" true (validate_skill puts_a_status)
  ;;

  let test_called_effect_needs_a_body () =
    let called : Data.Vfx_t.called_vfx =
      { arrives = Some "stone/arrives"; leaves = Some "stone/leaves"; breaks = Some "stone/breaks" }
    in
    let vfx : Data.Vfx_t.skill_vfx =
      { triggered_release = None; show_all_links = None; element = None; cast = None; release = None; impact = None;
        area = None; held = None; called = Some called }
    in
    let base = Test_fixtures.minimal_skill in
    let calls : Data.Skill_t.skill =
      let child = `Summon (SummonControlValidationTests.summon ()) in
      { base with target_type = `None; execution_root = { base.execution_root with child } }
    in
    check bool "an effect on what it calls" true (validate_skill { calls with vfx = Some vfx });
    check bool "it calls nobody" false (validate_skill { base with vfx = Some vfx })
  ;;

  let revive_node ?(name = "revive") () : Data.Skill_t.skill_action_node_internal =
    `Hit
      { skill_action_node_type = `Hit; presentation_roles = None; zone = None; subdued_impact = None; combo_summary = None; strike_cue = None;
        name;
        hit_effect = effect [ scaler 50. ];
        along = None;
      once = None
      }
  ;;

  (* The minimal skill with its root child replaced and its target type set *)
  let skill target_type child : Data.Skill_t.skill =
    let base = Test_fixtures.minimal_skill in
    { base with
      target_type;
      execution_root = { base.execution_root with child }
    }
  ;;

  let test_validate_skill () =
    let sequence : Data.Skill_t.skill_action_node_internal =
      `Sequence
        { skill_action_node_type = `Sequence;
          name = "seq";
          children = [ revive_node () ];
          loop = 1
        }
    in
    check bool "a revive of a dead ally" true (validate_skill (skill `DeadAlly (revive_node ())));
    check bool "a revive nested in a sequence" true (validate_skill (skill `DeadAlly sequence));
    check bool "a revive on a living target" false (validate_skill (skill `Ally (revive_node ())));
    check
      bool
      "a dead ally target without a revive"
      false
      (validate_skill { Test_fixtures.minimal_skill with target_type = `DeadAlly });
    check bool "a skill without a revive" true (validate_skill Test_fixtures.minimal_skill)
  ;;

  let test_validate_execute_bonus () =
    check bool "30 percent, double" true (validate_execute_bonus (bonus 0.3 2.));
    check bool "the whole health" true (validate_execute_bonus (bonus 1. 1.));
    check bool "no health" false (validate_execute_bonus (bonus 0. 2.));
    check bool "over the whole health" false (validate_execute_bonus (bonus 1.2 2.));
    check bool "a penalty" false (validate_execute_bonus (bonus 0.3 0.5))
  ;;
end

let revive_hit_validation_tests =
  [ "validate_hit_effect", `Quick, ReviveHitValidationTests.test_validate_hit_effect;
    "execute and knockback", `Quick, ReviveHitValidationTests.test_execute_and_knockback;
    "pull", `Quick, ReviveHitValidationTests.test_pull;
    "hook", `Quick, ReviveHitValidationTests.test_hook;
    "gather", `Quick, ReviveHitValidationTests.test_gather;
    "trap", `Quick, ReviveHitValidationTests.test_trap;
    "an effect on what a skill calls", `Quick, ReviveHitValidationTests.test_called_effect_needs_a_body;
    "mana on hit", `Quick, ReviveHitValidationTests.test_mana_on_hit;
    "drain", `Quick, ReviveHitValidationTests.test_drain;
    "from behind", `Quick, ReviveHitValidationTests.test_from_behind;
    "trigger share", `Quick, ReviveHitValidationTests.test_trigger_share;
    ( "a_share_inside_a_trigger_is_accepted",
      `Quick,
      ReviveHitValidationTests.test_a_share_inside_a_trigger_is_accepted );
    ( "a_share_that_can_crit_is_rejected",
      `Quick,
      ReviveHitValidationTests.test_a_share_that_can_crit_is_rejected );
    ( "a_share_outside_a_trigger_is_rejected",
      `Quick,
      ReviveHitValidationTests.test_a_share_outside_a_trigger_is_rejected );
    "validate_execute_bonus", `Quick, ReviveHitValidationTests.test_validate_execute_bonus;
    "validate_skill", `Quick, ReviveHitValidationTests.test_validate_skill
  ]
;;

module EnrageValidationTests = struct
  let self_mechanic : Data.Effect_t.effect_target_mechanic_internal =
    `Self { mechanic_type = `Self }
  ;;

  let effect ?dispel ?(mechanic = self_mechanic) () : Data.Effect_t.status_effect =
    { target_mechanic = mechanic;
      target = `Any;
      durations = [];
      scalers = [];
      status = make_entity_reference ~entity_type:`Status ();
      dispel;
      drain = None;
      pulsed = None
    }
  ;;

  let test_validate_self_effects () =
    check bool "empty list" false (validate_self_effects []);
    check bool "one self effect" true (validate_self_effects [ effect () ]);
    check
      bool
      "dispel is invalid"
      false
      (validate_self_effects [ effect ~dispel:true () ]);
    check
      bool
      "a circle is invalid"
      false
      (validate_self_effects
         [ effect
             ~mechanic:(`Circle { mechanic_type = `Circle; hit_count = 1; radius = 1.; inner = None; floor = None; most_hurt = None; siblings_only = None })
             ()
         ])
  ;;
end

module LevelGrowthValidationTests = struct
  let test_growth () =
    check bool "absent" true (validate_growth None);
    check bool "zero" true (validate_growth (Some 0.));
    check bool "positive" true (validate_growth (Some 2.5));
    check bool "negative" false (validate_growth (Some (-0.1)))
  ;;

  let test_cooldown_per_level () =
    check bool "absent" true (validate_cooldown_per_level None);
    check bool "small" true (validate_cooldown_per_level (Some 0.02));
    check bool "too large" false (validate_cooldown_per_level (Some 0.2));
    check bool "negative" false (validate_cooldown_per_level (Some (-0.01)))
  ;;

  let test_max_level () =
    check bool "absent" true (validate_max_level None);
    check bool "one" true (validate_max_level (Some 1));
    check bool "zero" false (validate_max_level (Some 0))
  ;;

  let test_monster_growth () =
    check bool "absent" true (validate_monster_growth None);
    check bool "flat" true (validate_monster_growth (Some 0.));
    check bool "one" true (validate_monster_growth (Some 1.));
    check bool "three" true (validate_monster_growth (Some 3.));
    check bool "negative" false (validate_monster_growth (Some (-0.1)));
    check bool "above three" false (validate_monster_growth (Some 3.1))
  ;;
end

let level_growth_validation_tests =
  [ "growth", `Quick, LevelGrowthValidationTests.test_growth;
    "cooldown_per_level", `Quick, LevelGrowthValidationTests.test_cooldown_per_level;
    "max_level", `Quick, LevelGrowthValidationTests.test_max_level
  ; "monster_growth", `Quick, LevelGrowthValidationTests.test_monster_growth
  ]
;;

let enrage_validation_tests =
  [ ( "validate_self_effects",
      `Quick,
      EnrageValidationTests.test_validate_self_effects )
  ]
;;

module PackTraitValidationTests = struct
  let trait ?multipliers ?renew ?below_health ?hunts_healers () : Data.Pack_trait_t.pack_trait =
    { metadata = Test_fixtures.minimal_metadata; glyph = `Shield; multipliers; renew; below_health; hunts_healers }
  ;;

  let valid trait = Data.Pack_trait_v.validate_pack_trait [] trait = None

  let pack_trait_json =
    {|{"metadata":{"title":"Shielded","description":""},"glyph":"Shield",
       "renew":{"every":8,"effects":[{"target_mechanic":{"type":"Self"},"target":"Ally",
         "durations":[{"type":"Chrono","value":8}],
         "scalers":[{"base":0,"scaling":{"min":0.1,"max":0.1},"stat":"Health"}],
         "status":{"owner":"Octoio","type":"Status","key":"Ward","version":1,"id":"Octoio:Status:Ward:1"}}]},
       "multipliers":[{"stat":"MovementSpeed","multiplier":1.25}],
       "below_health":{"below":0.3,"effects":[]},
       "hunts_healers":true}|}
  ;;

  let test_parse () =
    let parsed = Data.Pack_trait_j.pack_trait_of_string pack_trait_json in
    check bool "glyph" true (parsed.glyph = `Shield);
    check bool "renew every" true (Option.map (fun (r : Data.Pack_trait_t.renewed_effects) -> r.every) parsed.renew = Some 8.);
    check bool "multiplier" true
      (parsed.multipliers = Some [ { Data.Pack_trait_t.stat = `MovementSpeed; multiplier = 1.25 } ]);
    check bool "hunts healers" true (parsed.hunts_healers = Some true);
    check bool "below health" true
      (Option.map (fun (b : Data.Pack_trait_t.low_health_effects) -> b.below) parsed.below_health = Some 0.3)
  ;;

  let self_effect = EnrageValidationTests.effect ()

  let test_effect_not_on_self () =
    let circle =
      EnrageValidationTests.effect
        ~mechanic:(`Circle { mechanic_type = `Circle; hit_count = 1; radius = 1.; inner = None; floor = None; most_hurt = None; siblings_only = None })
        ()
    in
    check bool "a renewed effect on Self" true (valid (trait ~renew:{ every = 8.; effects = [ self_effect ] } ()));
    check bool "a renewed effect on a circle" false (valid (trait ~renew:{ every = 8.; effects = [ circle ] } ()));
    check bool "a below-health effect on a circle" false
      (valid (trait ~below_health:{ below = 0.3; effects = [ circle ] } ()))
  ;;

  let test_trait_that_does_nothing () =
    check bool "nothing" false (valid (trait ()));
    check bool "an empty multiplier list" false (valid (trait ~multipliers:[] ()));
    check bool "hunts_healers false" false (valid (trait ~hunts_healers:false ()));
    check bool "hunts_healers true" true (valid (trait ~hunts_healers:true ()))
  ;;

  let test_numbers () =
    check bool "multiplier 0" false (valid (trait ~multipliers:[ { stat = `Health; multiplier = 0. } ] ()));
    check bool "renew every 0.5" false (valid (trait ~renew:{ every = 0.5; effects = [ self_effect ] } ()));
    check bool "below 1" false (valid (trait ~below_health:{ below = 1.; effects = [ self_effect ] } ()));
    check bool "below 0" false (valid (trait ~below_health:{ below = 0.; effects = [ self_effect ] } ()))
  ;;

  let trait_ref key = make_entity_reference ~entity_type:`PackTrait ~key ()

  let test_pack_traits () =
    let ok share traits = validate_pack_traits { share; traits } in
    check bool "a quarter of packs" true (ok 0.25 [ trait_ref "Swift"; trait_ref "Shielded" ]);
    check bool "every pack" true (ok 1. [ trait_ref "Swift" ]);
    check bool "share 0" false (ok 0. [ trait_ref "Swift" ]);
    check bool "share above 1" false (ok 1.5 [ trait_ref "Swift" ]);
    check bool "an empty trait list" false (ok 0.25 []);
    check bool "a repeated trait" false (ok 0.25 [ trait_ref "Swift"; trait_ref "Swift" ]);
    check bool "a reference to another type" false
      (ok 0.25 [ make_entity_reference ~entity_type:`Status ~key:"Swift" () ])
  ;;
end

let pack_trait_validation_tests =
  [ ("parse", `Quick, PackTraitValidationTests.test_parse);
    ("an effect not on Self", `Quick, PackTraitValidationTests.test_effect_not_on_self);
    ("a trait that does nothing", `Quick, PackTraitValidationTests.test_trait_that_does_nothing);
    ("numbers", `Quick, PackTraitValidationTests.test_numbers);
    ("pack traits", `Quick, PackTraitValidationTests.test_pack_traits)
  ]
;;

module CurseValidationTests = struct
  let bomb : Data.Curse_t.volatile_bomb = { radius = 2.5; fuse_seconds = 1.5 }

  let look : Data.Curse_t.bomb_look =
    { title = "Volatile burst"; mark_fx = "world/volatile-mark"; burst_fx = "world/volatile-burst" }
  ;;

  let effect ?rate ?extra_adds ?affixes ?gold_multiplier ?pack_traits ?healing_multiplier ?price_multiplier ?shells ?shell_status ?volatile ?bomb ()
    : Data.Curse_t.curse_effect
    =
    { bomb;
      rate;
      extra_adds;
      affixes;
      gold_multiplier;
      pack_traits;
      healing_multiplier;
      price_multiplier;
      shells;
      shell_status;
      volatile
    }
  ;;

  let curse ?(order = 0) ranks : Data.Curse_t.curse =
    let bombs = List.exists (fun (e : Data.Curse_t.curse_effect) -> Option.is_some e.bomb) ranks in
    { metadata = Test_fixtures.minimal_metadata; order; ranks; bomb_look = (if bombs then Some look else None) }
  ;;

  let valid c = Data.Curse_v.validate_curse [] c = None

  let curse_json =
    {|{"metadata":{"title":"Tough Hides","description":"Monsters have 10 / 20% more Health."},"order":0,
       "ranks":[{"affixes":[{"name":"Tough Hides","stat":"Health","multiplier":1.1}]},
                {"affixes":[{"name":"Tough Hides","stat":"Health","multiplier":1.2}]}]}|}
  ;;

  let test_parse () =
    let parsed = Data.Curse_j.curse_of_string curse_json in
    check int "two ranks" 2 (List.length parsed.ranks);
    check bool "valid" true (valid parsed)
  ;;

  let test_rank_count () =
    let rank = effect ~rate:1.25 () in
    check bool "one rank" true (valid (curse [ rank ]));
    check bool "four ranks" true (valid (curse [ rank; rank; rank; rank ]));
    check bool "no rank" false (valid (curse []));
    check bool "five ranks" false (valid (curse [ rank; rank; rank; rank; rank ]))
  ;;

  let test_rank_that_changes_nothing () =
    let trait = make_entity_reference ~entity_type:`PackTrait ~key:"Swift" () in
    let affix : Data.Quest_t.tier_affix = { name = "Tough Hides"; stat = `Health; multiplier = 1.1; min_rank = None } in
    check bool "nothing" false (valid (curse [ effect () ]));
    check bool "rate 1" false (valid (curse [ effect ~rate:1. () ]));
    check bool "extra adds 0" false (valid (curse [ effect ~extra_adds:0. () ]));
    check bool "gold multiplier 1" false (valid (curse [ effect ~gold_multiplier:1. () ]));
    check bool "healing multiplier 1" false (valid (curse [ effect ~healing_multiplier:1. () ]));
    check bool "price multiplier 1" false (valid (curse [ effect ~price_multiplier:1. () ]));
    check bool "shells 0" false (valid (curse [ effect ~shells:0 () ]));
    check bool "volatile 0" false (valid (curse [ effect ~volatile:0. () ]));
    check bool "an empty affix list" false (valid (curse [ effect ~affixes:[] () ]));
    check bool "an affix at 1.0 only" false (valid (curse [ effect ~affixes:[ { affix with multiplier = 1. } ] () ]));
    check bool "a second rank that changes nothing" false (valid (curse [ effect ~rate:1.25 (); effect () ]));
    check bool "extra adds" true (valid (curse [ effect ~extra_adds:0.25 () ]));
    check bool "gold" true (valid (curse [ effect ~gold_multiplier:0.75 () ]));
    check bool "healing" true (valid (curse [ effect ~healing_multiplier:0.7 () ]));
    check bool "price" true (valid (curse [ effect ~price_multiplier:1.5 () ]));
    let shell = make_entity_reference ~entity_type:`Status ~key:"HardShell" () in
    check bool "shells" true (valid (curse [ effect ~shells:1 ~shell_status:shell () ]));
    check bool "shells without their status" false (valid (curse [ effect ~shells:1 () ]));
    check bool "a shell status without shells" false
      (valid (curse [ effect ~rate:1.25 ~shell_status:shell () ]));
    check bool "a shell status of another type" false
      (valid (curse [ effect ~shells:1 ~shell_status:(make_entity_reference ~entity_type:`Image ~key:"x" ()) () ]));
    check bool "volatile with its bomb" true (valid (curse [ effect ~volatile:1. ~bomb () ]));
    (* fey-rs H208 of #565: the bomb's size and fuse are the rank's *)
    check bool "volatile without its bomb" false (valid (curse [ effect ~volatile:1. () ]));
    check bool "a bomb without volatile" false (valid (curse [ effect ~rate:1.25 ~bomb () ]));
    check bool "a bomb too small" false (valid (curse [ effect ~volatile:1. ~bomb:{ bomb with radius = 0.1 } () ]));
    check bool "a bomb with no fuse" false (valid (curse [ effect ~volatile:1. ~bomb:{ bomb with fuse_seconds = 0. } () ]));
    (* fey-rs H232 of #565: the bombs' name and look are the curse's, one for every rank *)
    let bombs = curse [ effect ~volatile:1. ~bomb (); effect ~volatile:1.5 ~bomb () ] in
    check bool "two ranks share one look" true (valid bombs);
    check bool "bombs without their look" false (valid { bombs with bomb_look = None });
    check bool "a look without bombs" false
      (valid { (curse [ effect ~rate:1.25 () ]) with bomb_look = Some look });
    check bool "a look with no name" false (valid { bombs with bomb_look = Some { look with title = "" } });
    check bool "an affix" true (valid (curse [ effect ~affixes:[ affix ] () ]));
    check bool "pack traits" true (valid (curse [ effect ~pack_traits:{ share = 0.25; traits = [ trait ] } () ]))
  ;;

  let test_numbers () =
    check bool "rate below 0.1" false (valid (curse [ effect ~rate:0.05 () ]));
    check bool "negative extra adds" false (valid (curse [ effect ~extra_adds:(-0.5) () ]));
    check bool "gold below 0.1" false (valid (curse [ effect ~gold_multiplier:0.05 () ]));
    check bool "healing below 0.1" false (valid (curse [ effect ~healing_multiplier:0.05 () ]));
    check bool "healing above 1" false (valid (curse [ effect ~healing_multiplier:1.2 () ]));
    check bool "healing at 0.1" true (valid (curse [ effect ~healing_multiplier:0.1 () ]));
    check bool "price below 1" false (valid (curse [ effect ~price_multiplier:0.9 () ]));
    check bool "price above 3" false (valid (curse [ effect ~price_multiplier:3.5 () ]));
    check bool "price at 3" true (valid (curse [ effect ~price_multiplier:3. () ]));
    check bool "negative shells" false (valid (curse [ effect ~shells:(-1) () ]));
    check bool "negative volatile" false (valid (curse [ effect ~volatile:(-0.5) () ]));
    check bool "pack trait share 0" false
      (valid (curse [ effect ~pack_traits:{ share = 0.; traits = [ make_entity_reference ~entity_type:`PackTrait () ] } () ]));
    check bool "negative order" false (valid (curse ~order:(-1) [ effect ~rate:1.25 () ]))
  ;;

  let test_description_length () =
    let described n : Data.Curse_t.curse =
      { (curse [ effect ~rate:1.25 () ]) with
        metadata = { Test_fixtures.minimal_metadata with description = String.make n 'a' }
      }
    in
    check bool "80 characters" true (valid (described 80));
    check bool "81 characters" false (valid (described 81))
  ;;

  let definition ?(order = 0) ?pack_traits key : Data.Entity_t.entity_definition_internal =
    `Curse
      { Data.Entity_t.owner = "ownr";
        entity_type = `Curse;
        key;
        version = 1;
        id = "ownr:Curse:" ^ key ^ ":1";
        entity = curse ~order [ effect ~rate:1.25 ?pack_traits () ]
      }
  ;;

  let errors definitions = Gamedata.Validate.curse_error_messages definitions

  let test_orders_unique () =
    check int "distinct orders" 0 (List.length (errors [ definition ~order:0 "Restless"; definition ~order:1 "Crowded" ]));
    check int "a shared order" 2 (List.length (errors [ definition ~order:0 "Restless"; definition ~order:0 "Crowded" ]))
  ;;

  (* A shell takes a whole direct hit only as a HitShield status, and its stack holds every shell a monster carries:
     the largest rank of each curse naming it, summed over the curses. Any HitShield status may be the shell. *)
  let test_shell_status () =
    let shell_ref key = make_entity_reference ~entity_type:`Status ~key () in
    let shelled key ~order shells status : Data.Entity_t.entity_definition_internal =
      `Curse
        { Data.Entity_t.owner = "ownr";
          entity_type = `Curse;
          key;
          version = 1;
          id = "ownr:Curse:" ^ key ^ ":1";
          entity = curse ~order [ effect ~shells ~shell_status:(shell_ref status) () ]
        }
    in
    let status key size mechanic : Data.Entity_t.entity_definition_internal =
      let r = shell_ref key in
      `Status
        { Data.Entity_t.owner = r.owner;
          entity_type = `Status;
          key;
          version = r.version;
          id = r.id;
          entity =
            { Test_fixtures.minimal_status with
              mechanic;
              stack = { Test_fixtures.minimal_status.stack with size }
            }
        }
    in
    let hit_shield : Data.Status_t.status_effect_mechanic_internal = `HitShield { Data.Status_t.mechanic_type = `HitShield } in
    let messages definitions = String.concat "\n" (errors definitions) in
    check (list string) "another HitShield status is a shell" []
      (errors [ shelled "Hard" ~order:0 2 "StoneShell"; status "StoneShell" 2 hit_shield ]);
    check bool "a StatChange status is no shell" true
      (Base.String.is_substring ~substring:"a HitShield status"
         (messages
            [ shelled "Hard" ~order:0 1 "StoneShell"; status "StoneShell" 1 Test_fixtures.minimal_status.mechanic ]));
    let with_status key edit =
      match status key 2 hit_shield with
      | `Status d -> `Status { d with entity = edit d.entity }
      | d -> d
    in
    check bool "a shell with a duration" true
      (Base.String.is_substring ~substring:"no `duration`"
         (messages
            [ shelled "Hard" ~order:0 2 "StoneShell";
              with_status "StoneShell" (fun s -> { s with Data.Status_t.duration = Some 5. }) ]));
    check bool "a shell that breaks on a burst" true
      (Base.String.is_substring ~substring:"no `break_burst`"
         (messages
            [ shelled "Hard" ~order:0 2 "StoneShell";
              with_status "StoneShell" (fun s -> { s with Data.Status_t.break_burst = Some 0.2 }) ]));
    let rank_curse key effects : Data.Entity_t.entity_definition_internal =
      `Curse
        { Data.Entity_t.owner = "ownr"; entity_type = `Curse; key; version = 1; id = "ownr:Curse:" ^ key ^ ":1";
          entity = curse ~order:5 effects }
    in
    check (list string) "0 shells and no status are none" []
      (errors [ rank_curse "Plain" [ effect ~rate:1.25 ~shells:0 () ] ]);
    let has substring definitions = Base.String.is_substring ~substring (messages definitions) in
    check bool "0 shells naming a status" true
      (has "a rank with no shells names no shell status"
         [ rank_curse "Plain" [ effect ~rate:1.25 ~shells:0 ~shell_status:(shell_ref "StoneShell") () ];
           status "StoneShell" 2 hit_shield ]);
    check bool "shells naming no status" true
      (has "a rank with shells names its shell status" [ rank_curse "Plain" [ effect ~shells:1 () ] ]);
    check bool "negative shells" true
      (has "a rank's -1 shells are out of range"
         [ rank_curse "Plain" [ effect ~shells:(-1) ~shell_status:(shell_ref "StoneShell") () ] ]);
    check bool "more shells than fey-rs counts" true
      (has "a rank's 4294967296 shells are out of range: 0 to 4294967295"
         [ rank_curse "Plain" [ effect ~shells:4294967296 ~shell_status:(shell_ref "StoneShell") () ] ]);
    let accumulating =
      match status "StoneShell" 1 hit_shield with
      | `Status d -> `Status { d with entity = { d.entity with stack = { d.entity.stack with accumulate = Some true } } }
      | d -> d
    in
    let accumulating_as key =
      match accumulating with
      | `Status d ->
        let r = shell_ref key in
        `Status { d with key; id = r.id }
      | d -> d
    in
    check bool "two curses of the most shells each" true
      (has "Curse Harder: the curses together give more than 4294967295 shells"
         [ shelled "Hard" ~order:0 4294967295 "StoneShell"; shelled "Harder" ~order:1 4294967295 "StoneShell";
           accumulating ]);
    check bool "the most shells of one status and one of another" true
      (has "Curse Harder: the curses together give more than 4294967295 shells"
         [ shelled "Hard" ~order:0 4294967295 "StoneShell"; shelled "Harder" ~order:1 1 "IronShell";
           accumulating; accumulating_as "IronShell" ]);
    check (list string) "one fewer, and one of another" []
      (errors
         [ shelled "Hard" ~order:0 4294967294 "StoneShell"; shelled "Harder" ~order:1 1 "IronShell";
           accumulating; accumulating_as "IronShell" ]);
    let two_ranks : Data.Entity_t.entity_definition_internal =
      rank_curse "Hard"
        [ effect ~shells:4294967295 ~shell_status:(shell_ref "StoneShell") ();
          effect ~shells:4294967295 ~shell_status:(shell_ref "IronShell") () ]
    in
    check (list string) "two ranks of one curse: one is taken" []
      (errors [ two_ranks; accumulating; accumulating_as "IronShell" ]);
    check (list string) "one curse of the most shells" []
      (errors [ shelled "Hard" ~order:0 4294967295 "StoneShell"; accumulating ]);
    check bool "the stack holds the shells of every curse" true
      (Base.String.is_substring ~substring:"its stack holds 2 but a monster carries 3 shells"
         (messages
            [ shelled "Hard" ~order:0 2 "StoneShell";
              shelled "Harder" ~order:1 1 "StoneShell";
              status "StoneShell" 2 hit_shield ]))
  ;;

  (* A curse that names a PackTrait no entity defines fails the dataset's reference check. *)
  let test_missing_pack_trait () =
    let trait = PackTraitValidationTests.trait_ref "Swift" in
    let restless = definition ~pack_traits:{ share = 0.25; traits = [ trait ] } "Restless" in
    let swift : Data.Entity_t.entity_definition_internal =
      `PackTrait
        { Data.Entity_t.owner = trait.owner;
          entity_type = `PackTrait;
          key = trait.key;
          version = trait.version;
          id = trait.id;
          entity = PackTraitValidationTests.trait ~hunts_healers:true ()
        }
    in
    let missing definitions =
      let dataset =
        List.fold_left
          (fun acc d -> Gamedata.Dataset.add_definition d acc)
          Gamedata.Dataset.{ entity_index_container = { indices = [] }; definitions = []; errors = [] }
          definitions
      in
      List.exists
        (fun ({ error; _ } : Gamedata.Dataset.dataset_error) ->
          Option.fold ~none:false
            ~some:(fun e ->
              let message = Atdgen_runtime.Util.Validation.string_of_error e in
              Base.String.is_substring message ~substring:"Entity reference not found"
              && Base.String.is_substring message ~substring:trait.id)
            error)
        (Gamedata.Validate.validate_entity_definitions dataset).errors
    in
    check bool "a missing PackTrait is refused" true (missing [ ("data/json/curse/restless.curse.json", restless) ]);
    check bool "a defined PackTrait is found" false
      (missing [ ("data/json/curse/restless.curse.json", restless); ("data/json/swift.packtrait.json", swift) ])
  ;;
end

let curse_validation_tests =
  [ ("parse", `Quick, CurseValidationTests.test_parse);
    ("rank count", `Quick, CurseValidationTests.test_rank_count);
    ("a rank that changes nothing", `Quick, CurseValidationTests.test_rank_that_changes_nothing);
    ("numbers", `Quick, CurseValidationTests.test_numbers);
    ("description length", `Quick, CurseValidationTests.test_description_length);
    ("orders unique", `Quick, CurseValidationTests.test_orders_unique);
    ("a curse shell is a HitShield holding every shell", `Quick, CurseValidationTests.test_shell_status);
    ("a curse naming a missing PackTrait", `Quick, CurseValidationTests.test_missing_pack_trait)
  ]
;;

module ConeAndBurstValidationTests = struct
  let cone ?turned angle radius : Data.Effect_t.effect_target_mechanic_cone =
    { mechanic_type = `Cone; hit_count = 1; radius; angle; turned }
  ;;

  let valid c = Data.Effect_v.validate_effect_target_mechanic_cone [] c = None

  let test_cone () =
    check bool "a rear arc" true (valid (cone ~turned:180. 160. 3.5));
    check bool "turned to the left" true (valid (cone ~turned:(-75.) 38. 3.5));
    check bool "turned by nothing" false (valid (cone ~turned:0. 38. 3.5));
    check bool "turned past the back" false (valid (cone ~turned:181. 38. 3.5));
    check bool "a full circle" true (valid (cone 360. 3.));
    check bool "no opening" false (valid (cone 0. 3.));
    check bool "over a full circle" false (valid (cone 361. 3.));
    check bool "a negative reach" false (valid (cone 90. (-1.)))
  ;;

  let test_ring () =
    let circle inner = validate_circle { mechanic_type = `Circle; hit_count = 1; radius = 5.; inner; floor = None; most_hurt = None; siblings_only = None } in
    check bool "a whole circle" true (circle None);
    check bool "a ring" true (circle (Some 3.));
    check bool "a hole as wide as the circle" false (circle (Some 5.))
  ;;

  let test_break_burst () =
    check bool "no threshold" true (validate_break_burst None);
    check bool "fifteen percent" true (validate_break_burst (Some 0.15));
    check bool "the whole health" true (validate_break_burst (Some 1.));
    check bool "nothing" false (validate_break_burst (Some 0.));
    check bool "over the whole health" false (validate_break_burst (Some 1.5));
    check bool "not a number" false (validate_break_burst (Some Float.nan))
  ;;

  let test_fixed_strength () =
    List.iter
      (fun fixed_strength ->
        let status = { Test_fixtures.minimal_status with fixed_strength; duration = Some 6. } in
        let parsed = Data.Status_j.status_of_string (Data.Status_j.string_of_status status) in
        check (option bool) "optional fixed strength" fixed_strength parsed.fixed_strength;
        check bool "valid status" true (validate_status parsed))
      [ None; Some false; Some true ];
    let open Data.Status_t in
    let valid mechanic fixed_strength =
      validate_status { Test_fixtures.minimal_status with mechanic; fixed_strength; kind = Some `Physical }
    in
    List.iter
      (fun mechanic ->
        check bool "can opt out of scaling" true (valid mechanic (Some true)))
      [ `Shield { mechanic_type = `Shield };
        `HitOverTime { mechanic_type = `HitOverTime; hit = `Damage; tick_rate = 1. }
      ];
    List.iter
      (fun mechanic ->
        check bool "already fixed" false (valid mechanic (Some true));
        check bool "explicit false" true (valid mechanic (Some false));
        check bool "no flag" true (valid mechanic None))
      [ `CrowdControl { mechanic_type = `CrowdControl; effect = `Root };
        `Control
          { mechanic_type = `Control; mode = `Dominate; possess_hostile = None; swap_guard = None; windup_secs = Some 2.0 };
        `Submerge { mechanic_type = `Submerge; vanish = None };
        `HitShield { mechanic_type = `HitShield }
      ]
  ;;

  let test_keeps_through_death () =
    let status keeps mechanic = { Test_fixtures.minimal_status with keeps_through_death = keeps; mechanic } in
    let stat_change = Test_fixtures.minimal_status.mechanic in
    let body : Data.Status_t.status_effect_mechanic_shield = { mechanic_type = `Shield } in
    let shield : Data.Status_t.status_effect_mechanic_internal = `Shield body in
    check bool "a stat change kept" true (validate_keeps_through_death (status (Some true) stat_change));
    check bool "absent" true (validate_keeps_through_death (status None shield));
    check bool "false on a shield" true (validate_keeps_through_death (status (Some false) shield));
    check bool "a shield kept" false (validate_keeps_through_death (status (Some true) shield))
  ;;
end

let cone_and_burst_validation_tests =
  [ "cone", `Quick, ConeAndBurstValidationTests.test_cone;
    "a ring on the ground", `Quick, ConeAndBurstValidationTests.test_ring;
    "break_burst", `Quick, ConeAndBurstValidationTests.test_break_burst;
    "fixed_strength", `Quick, ConeAndBurstValidationTests.test_fixed_strength;
    "keeps_through_death", `Quick, ConeAndBurstValidationTests.test_keeps_through_death
  ]
;;

module DamageKindValidationTests = struct
  let skill_vfx element : Data.Vfx_t.skill_vfx =
    { element; cast = None; release = None; impact = None; area = None; held = None; called = None;
      triggered_release = None; show_all_links = None }
  ;;

  let skill kind element = { Test_fixtures.minimal_skill with kind; vfx = Option.map skill_vfx element }
  let status_vfx : Data.Vfx_t.status_vfx = { effect = "debuff/poison"; replaces_borrowed_ring = None; body = None; struck = None; ended = None }

  let test_triggered_release () =
    let valid ?(release = Some "physical/slash") duration_scale =
      let triggered_release = Some { Data.Vfx_t.mirror = None; duration_scale } in
      let vfx = Some { (skill_vfx None) with release; triggered_release } in
      validate_skill { Test_fixtures.minimal_skill with vfx }
    in
    check bool "default duration" true (valid None);
    check bool "missing release" false (valid ~release:None None);
    check bool "empty release" false (valid ~release:(Some "") None);
    List.iter (fun x -> check bool "valid duration" true (valid (Some x)))
      [ 1.5; 1e-38; 1e38 ];
    List.iter (fun x -> check bool "invalid duration" false (valid (Some x)))
      [ 0.; -1.; infinity; nan; 1e-50; 1e-40; 1e50 ]
  ;;

  let test_absorption () =
    let valid effect =
      let projectile_absorbed_fx = Some { Data.Balance_t.effect; element = `Frost } in
      balance_ok { Test_fixtures.minimal_balance with projectile_absorbed_fx }
    in
    check bool "optional" true (balance_ok Test_fixtures.minimal_balance);
    check bool "valid key" true (valid "arcane/hit");
    check bool "invalid key" false (valid "bad//key")
  ;;

  let hit_over_time : Data.Status_t.status_effect_mechanic_internal =
    `HitOverTime { mechanic_type = `HitOverTime; hit = `Damage; tick_rate = 1. }
  ;;

  let status ?(mechanic = Test_fixtures.minimal_status.mechanic) kind vfx =
    { Test_fixtures.minimal_status with mechanic; kind; vfx }
  ;;

  let test_skill_element_differs_from_its_kind () =
    check bool "no vfx" true (validate_skill (skill `Fire None));
    check bool "the look of the kind" true (validate_skill (skill `Fire (Some None)));
    check bool "Lightning uses its own colour" true (validate_skill (skill `Lightning (Some None)));
    check bool "a Holy look on a Lightning skill" true (validate_skill (skill `Lightning (Some (Some `Holy))));
    check bool "a Heal look on a Holy skill" true (validate_skill (skill `Holy (Some (Some `Heal))));
    check bool "the element repeats the kind" false (validate_skill (skill `Fire (Some (Some `Fire))))
  ;;

  let test_hit_over_time_names_its_kind () =
    check bool "a hit over time with a kind" true (validate_status (status ~mechanic:hit_over_time (Some `Poison) None));
    check bool "a hit over time without one" false (validate_status (status ~mechanic:hit_over_time None None));
    check bool "a stat change without one" true (validate_status (status None None));
    check bool "a stat change with one" true (validate_status (status (Some `Frost) None))
  ;;

  let test_a_status_effect_takes_the_colour_of_its_kind () =
    check bool "an effect and a kind" true (validate_status (status (Some `Poison) (Some status_vfx)));
    check bool "an effect with no colour" false (validate_status (status None (Some status_vfx)));
    let answers key = Data.Vfx_v.validate_status_vfx [] { status_vfx with struck = Some key; ended = Some key } = None in
    check (list bool) "the effects of a blow and of the end are keys" [ true; false ] (List.map answers [ "physical/glint"; "Glint" ]);
    let look ?light tint = Data.Vfx_v.validate_status_vfx [] { status_vfx with body = Some { tint; light; element = None; pattern = None } } = None in
    check bool "a tinted body" true (look 0.6 && look 1. && look ~light:2.5 0.6);
    check bool "a tint of nothing, or of more than all" false (look 0. || look 1.1);
    check bool "a light that reaches nowhere" false (look ~light:0. 0.6)
  ;;
end

let damage_kind_validation_tests =
  [ "triggered release", `Quick, DamageKindValidationTests.test_triggered_release;
    "absorption cue", `Quick, DamageKindValidationTests.test_absorption;
    "a skill's element differs from its kind", `Quick, DamageKindValidationTests.test_skill_element_differs_from_its_kind;
    "a hit over time names its kind", `Quick, DamageKindValidationTests.test_hit_over_time_names_its_kind;
    "a status's effect takes the colour of its kind", `Quick, DamageKindValidationTests.test_a_status_effect_takes_the_colour_of_its_kind
  ]
;;

module NestValidationTests = struct
  let nest burst_at burst_count : Data.Character_t.nest =
    { spawn_radius = 3.; burst_at; burst = make_entity_reference ~entity_type:`Character (); burst_count }
  ;;

  let valid n = Data.Character_v.validate_nest [] n = None

  let test_tuning () =
    let goo goo_splash_at =
      Data.Character_v.validate_character []
        { Test_fixtures.minimal_character with
          auto_attack = None;
          drop_table = make_entity_reference ~entity_type:`DropTable ();
          goo_splash_at
        }
      = None
    in
    let speed nest_speed_per_level = balance_ok { Test_fixtures.minimal_balance with nest_speed_per_level } in
    let roam roam_radius =
      let monster = make_entity_reference ~entity_type:`Character () in
      Data.Quest_v.validate_quest_action_start_escalation []
        { action_type = `StartEscalation; nest = monster; spawn = monster; interval = 60.;
          cap = 4; rewards = false; roam_radius } = None
    in
    check bool "no goo" true (goo None);
    check bool "splash" true (goo (Some 0.65));
    check bool "zero" false (goo (Some 0.));
    check bool "full" false (goo (Some 1.));
    check bool "constant speed" true (speed 0.);
    check bool "negative slope" false (speed (-0.1));
    (* fey-rs H205 of #565: what each light look is, a quest only names it *)
    let looks f = balance_ok { Test_fixtures.minimal_balance with light_looks = f Test_fixtures.minimal_light_looks } in
    let first = List.hd Test_fixtures.minimal_light_looks in
    check bool "the four looks" true (looks Fun.id);
    check bool "a look missing" false (looks List.tl);
    check bool "a look twice" false (looks (fun l -> first :: List.tl l @ [ first ]));
    check bool "a colour past full" false (looks (fun l -> { first with moon_colour = (1.2, 0.5, 0.5) } :: List.tl l));
    check bool "a sun under the ground" false (looks (fun l -> { first with sun = (-5., 20.) } :: List.tl l));
    check bool "a sky past full" false (looks (fun l -> { first with sky = Some (0., 0., 2.) } :: List.tl l));
    (* fey-rs H205 of #565: the gloom of a dark place is its data *)
    let gloom g = Data.Stage_v.validate_gloom [] g = None in
    check bool "the Mire's gloom" true (gloom Test_fixtures.minimal_gloom);
    check bool "nearer sight in no gloom than in the deepest" false
      (gloom { Test_fixtures.minimal_gloom with sight_near = 30. });
    check bool "no gloom levels" false (gloom { Test_fixtures.minimal_gloom with levels = 0. });
    check bool "an instant gain" false (gloom { Test_fixtures.minimal_gloom with gain_seconds = 0. });
    check bool "a hide shade past opaque" false (gloom { Test_fixtures.minimal_gloom with hide_shade = 1.5 });
    let pace f = balance_ok { Test_fixtures.minimal_balance with director = f Test_fixtures.minimal_director_pacing } in
    check bool "the shipped pace" true (pace Fun.id);
    check bool "a level takes time" false (pace (fun p -> { p with minutes_per_level = 0. }));
    check bool "later levels never come faster" false (pace (fun p -> { p with level_slowdown = 1. }));
    check bool "a monster costs a credit" false (pace (fun p -> { p with cost_unit = 0.5 }));
    check bool "a wave holds a monster" false (pace (fun p -> { p with wave_max = 0 }));
    check bool "a fixed gap" true (pace (fun p -> { p with wave_gap_min_seconds = 30; wave_gap_max_seconds = 30 }));
    check bool "a gap backwards" false (pace (fun p -> { p with wave_gap_min_seconds = 41 }));
    check bool "no grace" true (pace (fun p -> { p with wave_grace_seconds = 0 }));
    check bool "a wave needs an area" false (pace (fun p -> { p with wave_area_radius = 0. }));
    check bool "positive radius" true (roam 13.);
    check bool "zero radius" false (roam 0.)
  ;;

  let test_generated_nest () =
    check bool "zero radius" false (valid { (nest 0.5 3) with spawn_radius = 0. });
    check bool "half" true (valid (nest 0.5 3));
    check bool "never bursts" false (valid (nest 0. 3));
    check bool "bursts at full health" false (valid (nest 1. 3));
    check bool "bursts out nothing" false (valid (nest 0.5 0))
  ;;
end

let nest_validation_tests =
  [ "nest tuning", `Quick, NestValidationTests.test_tuning;
    "generated nest", `Quick, NestValidationTests.test_generated_nest ]
;;

let wildlife_validation_tests =
  let valid open_clearance = Data.Generator_v.validate_wildlife_rules [] { open_clearance } = None in
  [ ( "open clearance is positive",
      `Quick,
      fun () ->
        check bool "16.5" true (valid 16.5);
        check bool "zero" false (valid 0.);
        check bool "negative" false (valid (-1.)) )
  ]
;;

(* The traps of a maze (fey-rs #541, #898): a count range with min <= max (one at least), one effect at least, a row a
   kind, and a cycle for the spikes and for nothing else *)
let maze_traps_validation_tests =
  let effect : Data.Generator_t.ground_effect =
    { status = { id = "Octoio:Status:GlyphBurn:1"; owner = "Octoio"; entity_type = `Status; key = "GlyphBurn"; version = 1 };
      who = `Walkers; period = 1.; durations = [];
      magnitude = 0.6; path_cost = Some 6. }
  in
  let trap ?(effects = [ effect ]) ?(length = 1.6) ?inwards ?cycle ?(kind = `Glyph) min max : Data.Generator_t.maze_trap =
    { kind; count = { min; max }; length; inwards; cycle; effects }
  in
  let cycle : Data.Generator_t.trap_cycle = { rest = 3.; warning = 1.; up = 1.; sink = 0.5 } in
  let valid t = Data.Generator_v.validate_maze_trap [] t = None in
  let rows traps = Data.Validation.validate_maze_traps (Some traps) in
  [ ( "maze traps: count ordered, effects non-empty",
      `Quick,
      fun () ->
        check bool "4 to 6" true (valid (trap 4 6));
        check bool "one exactly" true (valid (trap 1 1));
        check bool "min above max" false (valid (trap 6 4));
        check bool "none at least" false (valid (trap 0 3));
        check bool "no effect" false (valid (trap ~effects:[] 4 6)) );
    ( "maze traps: a length inside a cell, a share inwards, seconds that pass",
      `Quick,
      fun () ->
        check bool "a point" false (valid (trap ~length:0. 1 1));
        check bool "through the next door" false (valid (trap ~length:4.5 1 1));
        check bool "all inwards" true (valid (trap ~inwards:1. 1 1));
        check bool "more than all" false (valid (trap ~inwards:1.5 1 1));
        check bool "a cycle" true (valid (trap ~kind:`Spikes ~cycle 1 1));
        check bool "no warning" false (valid (trap ~kind:`Spikes ~cycle:{ cycle with warning = 0. } 1 1)) );
    ( "maze traps: a row a kind, a cycle for the spikes alone",
      `Quick,
      fun () ->
        let spikes = trap ~kind:`Spikes ~cycle 1 1 in
        check bool "none" true (Data.Validation.validate_maze_traps None);
        check bool "an empty list" false (rows []);
        check bool "one of each" true (rows [ trap 4 6; trap ~kind:`SoftWax 1 2; spikes ]);
        check bool "a kind twice" false (rows [ trap 4 6; trap 1 1 ]);
        check bool "spikes that never come" false (rows [ trap ~kind:`Spikes 1 1 ]);
        check bool "a glyph that goes off" false (rows [ trap ~cycle 1 1 ]) )
  ]
;;

module BodyRadiusValidationTests = struct
  (* The minimal character is not a valid entity on its own (placeholder references): the radius counts only
     when it changes what the validator says about it. *)
  let verdict body_radius =
    Data.Character_v.validate_character [] { Test_fixtures.minimal_character with body_radius }
  ;;

  let test_body_radius () =
    let baseline = verdict None in
    check bool "a rat's body adds nothing" true (verdict (Some 0.6) = baseline);
    check bool "the least adds nothing" true (verdict (Some 0.1) = baseline);
    check bool "a point is refused" true (verdict (Some 0.05) <> baseline);
    check bool "negative is refused" true (verdict (Some (-0.6)) <> baseline)
  ;;
end

let body_radius_validation_tests =
  [ "body_radius", `Quick, BodyRadiusValidationTests.test_body_radius ]
;;

(* #24: a block chance is a share, refused outside 0 to 1; so is the share of a blocked hit that lands *)
module BlockValidationTests = struct
  let sheet_valid block_chance =
    Data.Stat_v.validate_stat_sheet [] { Test_fixtures.minimal_stat_sheet with block_chance } = None
  ;;

  let balance_valid block_taken =
    Data.Balance_v.validate_balance [] { Test_fixtures.minimal_balance with block_taken } = None
  ;;

  let test_block_chance () =
    check bool "absent" true (sheet_valid None);
    check bool "a shield's 0.12" true (sheet_valid (Some 0.12));
    check bool "above 1 is refused" false (sheet_valid (Some 1.2));
    check bool "negative is refused" false (sheet_valid (Some (-0.1)))
  ;;

  let test_block_taken () =
    check bool "half" true (balance_valid 0.5);
    check bool "above 1 is refused" false (balance_valid 1.5);
    check bool "negative is refused" false (balance_valid (-0.5))
  ;;
end

let block_validation_tests =
  [ "block chance is a share", `Quick, BlockValidationTests.test_block_chance;
    "block taken is a share", `Quick, BlockValidationTests.test_block_taken ]
;;

(* fey-rs H202 of #565: the hero's look options are balance data *)
module HeroLookTests = struct
  let base = Test_fixtures.minimal_hero_look
  let ok hero_look = Data.Balance_v.validate_balance [] { Test_fixtures.minimal_balance with hero_look } = None

  let test_hero_look () =
    check bool "one of each layer" true (ok base);
    check bool "no hair" false (ok { base with hairs = [] });
    check bool "a hair of another layer" false (ok { base with hairs = [ "beard.full" ] });
    check bool "a hair twice" false (ok { base with hairs = [ "hair.bald"; "hair.bald" ] });
    check
      bool
      "a beard for no body"
      false
      (ok { base with beards = [ { key = "beard.none"; bodies = [] } ] });
    check
      bool
      "no beard for the male body"
      false
      (ok { base with beards = [ { key = "beard.none"; bodies = [ `Female ] } ] });
    check bool "a bare hair that is not an option" false (ok { base with bare = { base.bare with hair = "hair.bob" } });
    check
      bool
      "a bare hair colour not allowed on the bare skin"
      false
      (ok { base with bare = { base.bare with haircolor = "haircolor.grey" } })
  ;;
end

let hero_look_tests = [ "hero look options", `Quick, HeroLookTests.test_hero_look ]

module MerchantKeeperTests = struct
  let valid keeper =
    Data.Anchor_v.validate_anchor_merchant [] (Test_fixtures.minimal_anchor_merchant keeper) = None
  ;;

  let test_keeper () =
    check bool "a character keeps the shop" true (valid (make_entity_reference ~entity_type:`Character ~key:"TheMerchant" ()));
    check bool "an item does not" false (valid (make_entity_reference ~entity_type:`Equipment ~key:"TheMerchant" ()))
  ;;

  (* fey-rs H201 of #565: the grateful terms of a won escort are data, a count and a share *)
  let test_grateful () =
    let keeper = make_entity_reference ~entity_type:`Character ~key:"TheMerchant" () in
    let with_grateful extra_stock discount =
      Data.Anchor_v.validate_anchor_merchant
        []
        { (Test_fixtures.minimal_anchor_merchant keeper) with grateful = { extra_stock; discount } }
      = None
    in
    check bool "two more pieces, a tenth off" true (with_grateful 2 0.1);
    check bool "nothing more" true (with_grateful 0 0.);
    check bool "fewer pieces is refused" false (with_grateful (-1) 0.1);
    check bool "a discount over the whole price is refused" false (with_grateful 2 1.5);
    check bool "a negative discount is refused" false (with_grateful 2 (-0.1))
  ;;
end

let merchant_keeper_tests =
  [ "keeper is a character", `Quick, MerchantKeeperTests.test_keeper;
    "grateful terms are a count and a share", `Quick, MerchantKeeperTests.test_grateful ]

module ChestTests = struct
  let chest ?(guard_type = `Anchor) min_quality : Data.Anchor_t.anchor_chest =
    { anchor_type = `Chest;
      body = None;
      metadata = Test_fixtures.minimal_metadata;
      transform = Test_fixtures.minimal_transform;
      binding = None;
      model = "Chest";
      min_quality;
      guard = make_entity_reference ~entity_type:guard_type ~key:"guards" ()
    }
  ;;

  let valid ?guard_type q = Data.Anchor_v.validate_anchor_chest [] (chest ?guard_type q) = None

  let test_min_quality () =
    check
      (list bool)
      "a chest promises Uncommon to Epic"
      [ false; false; true; true; true; false ]
      (List.map valid [ `None; `Common; `Uncommon; `Rare; `Epic; `Legendary ])
  ;;

  let test_guard_is_an_anchor () =
    check bool "an anchor" true (valid `Uncommon);
    check bool "not a character" false (valid ~guard_type:`Character `Uncommon)
  ;;
end

let chest_tests =
  [ "min_quality", `Quick, ChestTests.test_min_quality;
    "guard is an anchor", `Quick, ChestTests.test_guard_is_an_anchor
  ]
;;

module DropValidationTests = struct
  let test_gate () =
    let gate ?min_level ?min_rank ?lower_rank_weight () : Data.Drop_t.drop_gate =
      { min_level; min_rank; lower_rank_weight; monsters = None }
    in
    check bool "empty gate" true (validate_drop_gate (gate ()));
    check bool "level 1" true (validate_drop_gate (gate ~min_level:1 ()));
    check bool "level 0" false (validate_drop_gate (gate ~min_level:0 ()));
    check bool "boss" true (validate_drop_gate (gate ~min_rank:`Boss ()));
    check bool "rank Normal is a no-op" false (validate_drop_gate (gate ~min_rank:`Normal ()));
    check
      bool
      "lower weight with a rank"
      true
      (validate_drop_gate (gate ~min_rank:`Strong ~lower_rank_weight:1 ()));
    check
      bool
      "lower weight without a rank"
      false
      (validate_drop_gate (gate ~lower_rank_weight:1 ()));
    check
      bool
      "lower weight 0"
      false
      (validate_drop_gate (gate ~min_rank:`Strong ~lower_rank_weight:0 ()))
  ;;

  let test_weights () =
    let w common uncommon rare epic legendary : Data.Drop_t.rarity_weights =
      { common; uncommon; rare; epic; legendary }
    in
    check bool "positive sum" true (validate_rarity_weights (w 0 0 0 0 1));
    check bool "all zero" false (validate_rarity_weights (w 0 0 0 0 0))
  ;;

  let test_merchant_kinds () =
    let k equipment weapon : Data.Anchor_t.merchant_kind_weights = { equipment; weapon } in
    check bool "one kind" true (validate_merchant_kind_weights (k 0 1));
    check bool "both kinds" true (validate_merchant_kind_weights (k 1 1));
    check bool "no kind" false (validate_merchant_kind_weights (k 0 0))
  ;;

  let reward ?weapons ?gold kind : Data.Personal_quest_t.personal_reward =
    { kind; weight = None; weapons; gold; text = None; min_quality = None }
  ;;

  let weapon_ref = { Test_fixtures.minimal_entity_reference with Data.Common_t.entity_type = `Weapon }

  let test_personal_reward () =
    let ok = validate_personal_reward in
    let pool = [ weapon_ref; weapon_ref; weapon_ref ] in
    check bool "a cache with three weapons" true (ok (reward ~weapons:pool `WeaponCache));
    check bool "a cache without a pool" false (ok (reward `WeaponCache));
    check bool "a cache with an empty pool" false (ok (reward ~weapons:[] `WeaponCache));
    check bool "a cache with two weapons" false (ok (reward ~weapons:[ weapon_ref; weapon_ref ] `WeaponCache));
    check bool "gold with an amount" true (ok (reward ~gold:20 `Gold));
    check bool "gold without an amount" false (ok (reward `Gold));
    check bool "an armour cache names nothing" true (ok (reward `ArmourCache));
    check bool "a book names nothing" true (ok (reward `SkillBook));
    check bool "an armour cache with gold" false (ok (reward ~gold:5 `ArmourCache));
    check bool "a book with weapons" false (ok (reward ~weapons:[ weapon_ref ] `SkillBook));
    check bool "a cache with gold" false (ok (reward ~weapons:pool ~gold:5 `WeaponCache))
  ;;

  let test_sworn_quest () =
    let with_floor kind : Data.Personal_quest_t.personal_reward = { (reward kind) with min_quality = Some `Rare } in
    let quest ?oath rewards : Data.Personal_quest_t.personal_quest =
      { metadata = Test_fixtures.minimal_metadata;
        goal = { kind = `DefeatMonsters; count = 5; growth = None };
        rewards;
        goal_text = "Defeat {count} monsters";
        oath
      }
    in
    check bool "a floor on an armour cache" true (validate_personal_reward (with_floor `ArmourCache));
    check bool "a floor on gold" false (validate_personal_reward { (with_floor `Gold) with gold = Some 5 });
    check bool "a floor on a book" false (validate_personal_reward (with_floor `SkillBook));
    check bool "a plain quest" true (validate_personal_quest (quest [ reward `Gold ]));
    check bool "a sworn quest with a sure armour cache" true
      (validate_personal_quest (quest ~oath:`NoDeath [ with_floor `ArmourCache ]));
    check bool "a sworn quest with an armour cache and no floor" false
      (validate_personal_quest (quest ~oath:`NoFlask [ reward `ArmourCache ]));
    check bool "a sworn quest with another reward" false
      (validate_personal_quest (quest ~oath:`NoFlask [ with_floor `ArmourCache; reward ~gold:5 `Gold ]));
    check bool "a quest paying both caches" false
      (validate_personal_quest (quest [ reward ~weapons:[ weapon_ref; weapon_ref; weapon_ref ] `WeaponCache; reward `ArmourCache ]))
  ;;

  (* fey-rs #674: the first quest pays every reward of its data, so a quest (the first one included) names at
     least one *)
  let test_a_quest_with_no_reward_is_refused () =
    let quest rewards : Data.Personal_quest_t.personal_quest =
      { metadata = Test_fixtures.minimal_metadata;
        goal = { kind = `DefeatMonsters; count = 4; growth = None };
        rewards;
        goal_text = "Defeat {count} monsters";
        oath = None
      }
    in
    let valid q = Data.Personal_quest_v.validate_personal_quest [] q = None in
    check bool "a book" true (valid (quest [ reward `SkillBook ]));
    check bool "no reward" false (valid (quest []))
  ;;

  let test_vision_range_is_positive () =
    check bool "8" true (float_positive 8.);
    check bool "tiny" true (float_positive 0.01);
    check bool "zero" false (float_positive 0.);
    check bool "negative" false (float_positive (-1.));
    check bool "nan" false (float_positive Float.nan)
  ;;

  let test_personal_numbers () =
    check bool "growth absent" true (float_min_if_some 0. None);
    check bool "growth 0.5" true (float_min_if_some 0. (Some 0.5));
    check bool "growth negative" false (float_min_if_some 0. (Some (-0.1)));
    check bool "weight absent" true (int_min_if_some 1 None);
    check bool "weight 0" false (int_min_if_some 1 (Some 0));
    check bool "text absent" true (plain_message_if_some None);
    check bool "text empty" false (plain_message_if_some (Some ""));
    check bool "text with a tag" false (plain_message_if_some (Some "<b>x</b>"));
    check bool "text plain" true (plain_message_if_some (Some "your first weapon"))
  ;;

  let test_guarantee () =
    check bool "equipment" true (validate_guarantee_kind `Equipment);
    check bool "book" true (validate_guarantee_kind `SkillBook);
    let g ?per_player kind : Data.Drop_t.drop_guarantee =
      { min_rank = `Boss; kind; min_quality = `Rare; per_player }
    in
    check bool "per player equipment" true (validate_guarantee (g ~per_player:true `Equipment));
    check bool "per player weapon" true (validate_guarantee (g ~per_player:true `Weapon));
    check bool "per player book" false (validate_guarantee (g ~per_player:true `SkillBook));
    check bool "book without per_player" true (validate_guarantee (g `SkillBook));
    check bool "rare" true (validate_guarantee_quality `Rare);
    check bool "none" false (validate_guarantee_quality `None);
    check bool "tilt" true (float_min_if_some 0. (Some 0.5));
    check bool "negative tilt" false (float_min_if_some 0. (Some (-0.1)));
    check bool "nan tilt" false (float_min_if_some 0. (Some Float.nan));
    check bool "no bonus" true (int_min_if_some 0 None);
    check bool "negative bonus" false (int_min_if_some 0 (Some (-1)))
  ;;
end

let drop_validation_tests =
  [ ("validate_merchant_kind_weights", `Quick, DropValidationTests.test_merchant_kinds);
    ("validate_drop_gate", `Quick, DropValidationTests.test_gate);
    ("validate_rarity_weights", `Quick, DropValidationTests.test_weights);
    ("guarantee and tilt", `Quick, DropValidationTests.test_guarantee);
    ("validate_personal_reward", `Quick, DropValidationTests.test_personal_reward);
    ("a sworn quest", `Quick, DropValidationTests.test_sworn_quest);
    ("personal quest numbers", `Quick, DropValidationTests.test_personal_numbers);
    ("a personal quest with no reward is refused", `Quick, DropValidationTests.test_a_quest_with_no_reward_is_refused);
    ("vision range is positive", `Quick, DropValidationTests.test_vision_range_is_positive)
  ]
;;

module TriggerValidationTests = struct
  let hit_effect : Data.Effect_t.hit_effect =
    { hit_type = `Damage;
      scalers = [];
      target_mechanic = `Selected { mechanic_type = `Selected };
      target = `Enemy;
      hit_sound = make_entity_reference ~entity_type:`Sound ();
      can_crit = true;
      can_miss = true;
      school = None;
      execute = None;
      from_behind = None;
      knockback = None;
      pull = None;
      hook = None;
      gather = None;
      mana_on_hit = None;
      drain = None;
      drain_to_summoner = None;
      kind = None;
      trigger_share = None
    }
  ;;

  let hit_only : Data.Trigger_t.trigger_effect =
    { hit = Some hit_effect; status = None; skill = None; exclude_other = None; summon = None; echo = None; spread = None; imbue = None; imbued = None; whole = None; collapse = None; per_stack = None; gold = None; most_hurt = None; stacks = None; repeat_trap = None; heal_share = None; shorten_cooldowns = None; card_combo = None }
  ;;

  let trigger ?(key = "crit-bleed") ?(chance = 1.) ?(cooldown = 0.) ?min_amount ?min_amount_share
    ?status ?min_stacks ?first_attack ?once_per_blow ?own_basic_attack ?inflicts ?max_chain ?skip_ticks ?every ?skip_bosses ?skip_summons ?hurt_by_owner ?by_applier ?terminal ?repeats ?max_range ?(effects = [ hit_only ]) on
    : Data.Trigger_t.trigger
    =
    { key; text = None; on; kind = None; relation = None; centre = None; chance; cooldown; min_amount; min_amount_share; status; min_stacks; first_attack; once_per_blow; min_enemies = None; per_charge = None; own_basic_attack; below_share = None; in_turn = None; random_summon = None; inflicts; max_chain; skip_ticks; every; skip_bosses; skip_summons; hurt_by_owner; by_applier; repeats;
      max_range; label_skill = None; terminal; effects }
  ;;

  let test_validate_trigger_effect () =
    check bool "one hit" true (validate_trigger_effect hit_only);
    check
      bool
      "nothing"
      false
      (validate_trigger_effect { hit_only with hit = None });
    check
      bool
      "a hit and a skill"
      false
      (validate_trigger_effect
         { hit_only with skill = Some (make_entity_reference ~entity_type:`Skill ()) })
  ;;

  (* fey-rs#948 *)
  let test_validate_the_passives_of_the_axes () =
    let ok name = check bool name true and refused name = check bool name false in
    let bleed = make_entity_reference ~entity_type:`Status () in
    let purse : Data.Weapon_t.purse_bonus =
      { gold = 10; damage = 0.04; steps = 5; text = "Per ten gold" } in
    ok "gold steps" (validate_purse_bonus purse);
    refused "free step" (validate_purse_bonus { purse with gold = 0 });
    refused "no cap" (validate_purse_bonus { purse with steps = 0 });
    refused "no damage" (validate_purse_bonus { purse with damage = 0. });
    refused "no words" (validate_purse_bonus { purse with text = " " });
    let rule : Data.Weapon_t.critical_against =
      { chance = 0.3; status = Some bleed; affliction = None; text = "On a bleed" } in
    check bool "by status" true (validate_critical_against rule);
    check bool "by effect" true (validate_critical_against { rule with status = None; affliction = Some `Slow });
    check bool "two conditions" false (validate_critical_against { rule with affliction = Some `Root });
    check bool "no condition" false (validate_critical_against { rule with status = None });
    check bool "chance" false (validate_critical_against { rule with chance = 1.1 });
    let collapse = { hit_only with hit = None; collapse = Some { Data.Trigger_t.status = bleed; factor = None } } in
    let scaled factor = validate_trigger_effect { collapse with collapse = Some {status = bleed; factor = Some factor} } in
    check bool "amplified collapse" true (scaled 1.5);
    check bool "no zero collapse" false (scaled 0.);
    ok "a hit ends the stacks" (validate_trigger (trigger ~effects:[ collapse ] `Hit));
    refused "a kill ends the stacks" (validate_trigger (trigger ~effects:[ collapse ] `Kill));
    refused "a death ends the stacks" (validate_trigger (trigger ~effects:[ collapse ] `EnemyDeath));
    let for_each = { hit_only with per_stack = Some bleed } in
    ok "a crit for each stack" (validate_trigger (trigger ~effects:[ for_each ] `Crit));
    List.iter
      (fun on -> refused "for each stack on the dead" (validate_trigger (trigger ~effects:[ for_each ] on)))
      [ `Kill; `AllyDeath; `EnemyDeath ];
    refused "a hit and a collapse" (validate_trigger_effect { collapse with hit = hit_only.hit });
    ok "a hit for each stack" (validate_trigger_effect { hit_only with per_stack = Some bleed });
    refused "nothing for each stack" (validate_trigger_effect { collapse with per_stack = Some bleed });
    ok "a hit on one that bleeds" (validate_trigger (trigger ~status:bleed ~min_stacks:6 `Hit));
    ok "a hit with a status asks for one stack" (validate_trigger (trigger ~status:bleed `Hit));
    ok "a crit with a status asks for one stack" (validate_trigger (trigger ~status:bleed `Crit));
    refused "a kill with a count" (validate_trigger (trigger ~status:bleed ~min_stacks:6 `Kill));
    List.iter
      (fun on -> ok "a weapon blow" (validate_trigger (trigger ~own_basic_attack:true on)))
      [ `Hit; `Crit; `Kill ];
    refused "a heal is no weapon blow" (validate_trigger (trigger ~own_basic_attack:true `Heal));
    List.iter (fun on -> ok "once a blow" (validate_trigger (trigger ~once_per_blow:true on))) [ `Hit; `Crit; `StatusApplied ];
    ok "enemies on the same blow" (validate_trigger { (trigger `Hit) with min_enemies = Some 3 });
    refused "counting a death" (validate_trigger { (trigger `Kill) with min_enemies = Some 2 });
    refused "no enemies" (validate_trigger { (trigger `Crit) with min_enemies = Some 0 });
    refused "no jumps on a selected hit" (validate_trigger { (trigger `Hit) with per_charge = Some true });
    refused "no blow on a kill" (validate_trigger (trigger ~once_per_blow:true `Kill));
    let short = { hit_only with hit = None; shorten_cooldowns = Some 4. } in
    check bool "running skills" true (validate_trigger_effect short);
    refused "positive reduction" (validate_trigger_effect { short with shorten_cooldowns = Some 0. });
    refused "one action" (validate_trigger_effect { short with hit = Some hit_effect });
    let heal = { hit_effect with hit_type = `Heal; can_crit = false; scalers = [] } in
    let share = { hit_only with hit = Some heal; heal_share = Some 1. } in
    check bool "copy heal" true (validate_trigger_effect share);
    refused "cannot crit twice" (validate_trigger_effect { share with hit = Some { heal with can_crit = true } });
    refused "no share of damage" (validate_trigger_effect { hit_only with heal_share = Some 0.3 });
    refused "positive fraction" (validate_trigger_effect { share with heal_share = Some 0. });
    let effects = [ share ] in
    check bool "critical heal" true (validate_trigger (trigger ~effects ~terminal:true `Crit));
    refused "no further Heal" (validate_trigger (trigger ~effects `Heal));
    refused "only a heal" (validate_trigger (trigger ~effects ~terminal:true `Hit));
    let again = { hit_only with hit = None; repeat_trap = Some 1. } in
    ok "a second spring" (validate_trigger (trigger ~effects:[ again ] `TrapSprung));
    refused "only a trap can spring again" (validate_trigger (trigger ~effects:[ again ] `Hit));
    refused "a second spring has a delay" (validate_trigger_effect { again with repeat_trap = Some 0. });
    ok "a spring hits everyone caught" (validate_trigger { (trigger `TrapSprung) with centre = Some `Caught });
    refused "a caught enemy only takes damage"
      (validate_trigger { (trigger ~effects:[again] `TrapSprung) with centre = Some `Caught });
    refused "a hit has no catch" (validate_trigger { (trigger `Hit) with centre = Some `Caught });
    ok "a first attack" (validate_trigger (trigger ~first_attack:true `Hit));
    refused "a first attack on a crit" (validate_trigger (trigger ~first_attack:true `Crit))
  ;;

  (* fey-rs#948 *)
  let test_validate_the_words_of_the_common_passives () =
    let ok name = check bool name true and refused name = check bool name false in
    ok "a slow or a root" (validate_trigger (trigger ~inflicts:[ `Slow; `Root ] `StatusApplied));
    refused "a hit that inflicts" (validate_trigger (trigger ~inflicts:[ `Root ] `Hit));
    refused "nothing inflicted" (validate_trigger (trigger ~inflicts:[] `StatusApplied));
    refused "one thing twice" (validate_trigger (trigger ~inflicts:[ `Root; `Root ] `StatusApplied));
    let gold n = { hit_only with hit = None; gold = Some n } in
    ok "a piece of gold" (validate_trigger_effect (gold 1));
    refused "no gold" (validate_trigger_effect (gold 0));
    refused "a hit and gold" (validate_trigger_effect { (gold 1) with hit = hit_only.hit });
    refused "a stack count on a hit" (validate_trigger_effect { hit_only with stacks = Some 2 });
    ok "the most hurt" (validate_trigger_effect { hit_only with most_hurt = Some true });
    refused "gold for the most hurt" (validate_trigger_effect { (gold 1) with most_hurt = Some true });
    let stack = Data.Status_j.status_stack_of_string {|{"size":5,"scaling_strategy":"Additive","renews":true}|} in
    ok "a stack that is renewed" (validate_status_stack stack);
    ok "a full one is renewed too" (validate_status_stack { stack with full_stack = Some `RefreshAll });
    refused "one that drops its oldest" (validate_status_stack { stack with full_stack = Some `ReplaceOldest });
    refused "one without a cap" (validate_status_stack { stack with accumulate = Some true });
    refused "one that fades" (validate_status_stack { stack with decay = Some true })
  ;;

  let test_validate_a_spread_and_an_imbue () =
    let ok name = check bool name true and refused name = check bool name false in
    let scaler : Data.Effect_t.effect_scaling = { base = 0.5; scaling = { min = 0.; max = 0. }; stat = `AttackPower } in
    let mark key : Data.Common_t.entity_reference =
      { (make_entity_reference ~entity_type:`Status ()) with key; id = "Octoio:Status:" ^ key ^ ":1" }
    in
    ok "a spread" (validate_trigger_spread { scalers = [ scaler ]; sound = None });
    refused "a spread that ticks for nothing" (validate_trigger_spread { scalers = []; sound = None });
    ok "an imbue" (validate_trigger_imbue { marks = [ mark "Fire"; mark "Frost" ] });
    refused "no marks" (validate_trigger_imbue { marks = [] });
    refused "a mark twice" (validate_trigger_imbue { marks = [ mark "Fire"; mark "Fire" ] });
    let spread = { hit_only with hit = None; spread = Some { Data.Trigger_t.scalers = [ scaler ]; sound = None } } in
    let imbue = { hit_only with hit = None; imbue = Some { Data.Trigger_t.marks = [ mark "Fire" ] } } in
    let imbued = { hit_only with imbued = Some true } in
    refused "a hit and a spread" (validate_trigger_effect { spread with hit = hit_only.hit });
    refused "a spread and an imbue" (validate_trigger_effect { spread with imbue = imbue.imbue });
    ok "a hit of the mark's kind" (validate_trigger_effect imbued);
    refused "the mark's kind and one of its own"
      (validate_trigger_effect { imbued with hit = Some { hit_effect with kind = Some `Fire } });
    refused "an imbued nothing" (validate_trigger_effect { spread with imbued = Some true });
    ok "a hit spreads" (validate_trigger (trigger ~effects:[ spread ] `Hit));
    refused "a kill spreads" (validate_trigger (trigger ~effects:[ spread ] `Kill));
    let leaves = trigger ~key:"leaves" ~effects:[ imbue ] `CastFinish in
    let strikes = trigger ~key:"strikes" ~effects:[ imbued ] `Hit in
    ok "a finished cast imbues" (validate_trigger leaves);
    refused "a started cast imbues" (validate_trigger { leaves with on = `CastStart });
    ok "an imbued hit beside its imbue" (validate_triggers (Some [ leaves; strikes ]));
    refused "an imbued hit with none" (validate_triggers (Some [ strikes ]))
  ;;

  let test_validate_a_summon_and_an_echo () =
    let summon : Data.Trigger_t.trigger_summon =
      { character = make_entity_reference ~entity_type:`Character (); lifetime = 10.; health_share = 0.4;
        damage_share = 0.5; max_alive = 1; seek = None }
    in
    let ok name = check bool name true and refused name = check bool name false in
    ok "a summon" (validate_trigger_summon summon);
    ok "a hunter" (validate_trigger_summon { summon with seek = Some 10. });
    refused "lives no time" (validate_trigger_summon { summon with lifetime = 0. });
    refused "no health" (validate_trigger_summon { summon with health_share = 0. });
    refused "none may stand" (validate_trigger_summon { summon with max_alive = 0 });
    refused "hunts nowhere" (validate_trigger_summon { summon with seek = Some 0. });
    ok "an echo" (validate_trigger_echo { delay = 1.; share = 0.5; amounts_only = None });
    refused "an echo of nothing" (validate_trigger_echo { delay = 1.; share = 0.; amounts_only = None });
    let calls = { hit_only with hit = None; summon = Some summon } in
    ok "one summon" (validate_trigger_effect calls);
    refused "a hit and a summon" (validate_trigger_effect { hit_only with summon = Some summon });
    let echo = [ { hit_only with hit = None; echo = Some { Data.Trigger_t.delay = 1.; share = 0.5; amounts_only = None } } ] in
    ok "the echo of a finished cast" (validate_trigger (trigger ~terminal:true ~every:4 ~effects:echo `CastFinish));
    ok "the echo of the cast of whoever called the owner" (validate_trigger (trigger ~terminal:true ~effects:echo `SummonerCastFinish));
    refused "one of those that could start another" (validate_trigger (trigger ~effects:echo `SummonerCastFinish));
    refused "an echo that could start another" (validate_trigger (trigger ~effects:echo `CastFinish));
    refused "the echo of a hit" (validate_trigger (trigger ~terminal:true ~effects:echo `Hit));
    refused "every one is no count" (validate_trigger (trigger ~every:1 `CastFinish));
    List.iter
      (fun on -> ok "no boss, no summon" (validate_trigger (trigger ~skip_bosses:true ~skip_summons:true on)))
      [ `Kill; `EnemyDeath ];
    ok "a hit that spares bosses" (validate_trigger (trigger ~skip_bosses:true `Hit));
    refused "a hit asks not who called the victim" (validate_trigger (trigger ~skip_summons:true `Hit));
    refused "a heal asks no rank" (validate_trigger (trigger ~skip_bosses:true `Heal));
    ok "the death of one the owner hurt" (validate_trigger (trigger ~hurt_by_owner:true `EnemyDeath));
    refused "a kill is by the owner's hand anyway" (validate_trigger (trigger ~hurt_by_owner:true `Kill));
    let mark = make_entity_reference ~entity_type:`Status () in
    ok "a hit on one who carries four stacks" (validate_trigger (trigger ~status:mark ~min_stacks:4 `Hit));
    refused "a heal asks for no status" (validate_trigger (trigger ~status:mark `Heal));
    refused "only a skill goes off whole" (validate_trigger_effect { hit_only with whole = Some true });
    let applied = Some [ trigger ~by_applier:true `DamageTaken ] in
    ok "a status fires for the one who put it on" (validate_status_triggers applied);
    refused "a skill has no applier" (validate_textless_triggers applied);
    refused "an item has no applier"
      (validate_item_triggers (Some [ { (trigger ~by_applier:true `DamageTaken) with text = Some "x" } ]))
  ;;

  let test_validate_passives () =
    let passive : Data.Balance_t.passive = { key = "last-flame"; title = "Last Flame"; text = "It bursts."; triggers = [ trigger `Hit ] } in
    check bool "none" true (validate_passives []);
    check bool "one" true (validate_passives [ passive ]);
    check bool "one key twice" false (validate_passives [ passive; passive ]);
    check bool "no text" false (validate_passives [ { passive with text = " " } ]);
    check bool "no title" false (validate_passives [ { passive with title = "" } ]);
    check bool "no trigger" false (validate_passives [ { passive with triggers = [] } ]);
    check bool "a trigger with a text of its own" false
      (validate_passives [ { passive with triggers = [ { (trigger `Hit) with text = Some "x" } ] } ])
  ;;

  let burn : Data.Effect_t.status_effect =
    { target_mechanic = `Selected { mechanic_type = `Selected };
      target = `Enemy;
      durations = [];
      scalers = [];
      status = make_entity_reference ~entity_type:`Status ();
      dispel = None;
      drain = None;
      pulsed = None
    }
  ;;

  let test_a_drain_is_a_share_of_an_application () =
    let drains drain = validate_status_effect { burn with drain } in
    check bool "all of it" true (drains (Some 1.));
    check bool "none" false (drains (Some 0.));
    check bool "over the limit" false (drains (Some 5.1));
    check bool "a dispel drains nothing" false
      (validate_status_effect { burn with dispel = Some true; drain = Some 1. })
  ;;

  let test_a_pulsed_application_is_timed () =
    let pulsed ?dispel durations = validate_status_effect { burn with pulsed = Some true; dispel; durations } in
    let lasting duration value : Data.Effect_t.status_duration = { duration; value } in
    check bool "a little longer than a pulse" true (pulsed [ lasting `Chrono 0.13 ]);
    check bool "nothing ends it" false (pulsed []);
    check bool "no time" false (pulsed [ lasting `Chrono 0. ]);
    check bool "until the room ends" false (pulsed [ lasting `Room 0. ]);
    check bool "two times" false (pulsed [ lasting `Chrono 0.13; lasting `Chrono 6. ]);
    check bool "a dispel" false (pulsed ~dispel:true [])
  ;;

  let test_validate_patch () =
    let pulse = { hit_only with hit = None; status = Some burn } in
    let patch : Data.Status_t.patch =
      { when_ = `Death; radius = 3.; delay = None; every = None; seconds = None; effects = [ pulse ]; vfx = "fire/zone"; shelter = None }
    in
    let ok name patch = check bool name true (validate_patch patch) in
    let refused name patch = check bool name false (validate_patch patch) in
    ok "one pulse" patch;
    ok "one a stride, pulsing" { patch with when_ = `Steps 1.5; every = Some 1.; seconds = Some 4. };
    ok "a warning" { patch with delay = Some 1.5 };
    refused "no stride" { patch with when_ = `Steps 0. };
    refused "a delay of nothing" { patch with delay = Some 0. };
    refused "pulses without an end" { patch with every = Some 1. };
    refused "an end without pulses" { patch with seconds = Some 4. };
    refused "gone before the second pulse" { patch with every = Some 2.; seconds = Some 1. };
    refused "no pulse at its end" { patch with every = Some 2.; seconds = Some 5. };
    ok "a pulse at its end" { patch with every = Some 0.1; seconds = Some 0.7 };
    refused "a pulse between two ticks" { patch with every = Some 0.35; seconds = Some 3.5 };
    refused "no effect" { patch with effects = [] };
    refused "a hit aimed at an ally" { patch with effects = [ { pulse with status = Some { burn with target = `Ally } } ] };
    refused "an area of its own"
      { patch with
        effects =
          [ { pulse with
              status = Some { burn with target_mechanic = `Circle { mechanic_type = `Circle; hit_count = 1; radius = 4.; inner = None; floor = None; most_hurt = None; siblings_only = None } }
            } ]
      };
    refused "an echo"
      { patch with effects = [ { pulse with status = None; echo = Some { Data.Trigger_t.delay = 1.; share = 0.5; amounts_only = None } } ] };
    refused "a skill"
      { patch with
        effects = [ { pulse with status = None; skill = Some (make_entity_reference ~entity_type:`Skill ()) } ]
      };
    let shelter = { patch with effects = []; shelter = Some true; delay = Some 3.; every = Some 8.; seconds = Some 8. } in
    ok "a shelter" shelter;
    refused "a shelter that hurts" { shelter with effects = [ pulse ] };
    refused "a shelter that never sets" { shelter with delay = None };
    refused "a shelter without an end" { shelter with every = None; seconds = None }
  ;;

  let test_validate_crossing_wave () =
    let effects = [ { hit_only with hit = None; status = Some burn } ] in
    let wave : Data.Character_t.crossing_wave =
      { below = 0.3; every = 12.; warning = 2.; travel = 3.; gap = 5.; push = 4.; effects }
    in
    let valid w = Data.Character_v.validate_crossing_wave [] w = None in
    check bool "a marked crossing" true (valid wave);
    check bool "overlapping fronts" false (valid { wave with every = 4. });
    check bool "a closed gap" false (valid { wave with gap = 0. });
    check bool "no warning" false (valid { wave with warning = 0. })
  ;;

  let test_validate_closing_in () =
    let effects = [ { hit_only with hit = None; status = Some burn } ] in
    let floor : Data.Character_t.closing_in = { from = 18.; until = 4.; over = 60.; every = 1.; effects; vfx = "fire/zone" } in
    let valid c = Data.Character_v.validate_closing_in [] c = None in
    check bool "from the walls inwards" true (valid floor);
    check bool "outwards" false (valid { floor with until = 20. });
    check bool "without effect" false (valid { floor with effects = [] });
    check bool "in no time" false (valid { floor with over = 0. })
  ;;

  let test_validate_trigger () =
    check bool "plain trigger" true (validate_trigger (trigger `Crit));
    check bool "chance above one" false (validate_trigger (trigger ~chance:1.5 `Crit));
    check bool "negative chance" false (validate_trigger (trigger ~chance:(-0.1) `Crit));
    check bool "negative cooldown" false (validate_trigger (trigger ~cooldown:(-1.) `Hit));
    check bool "negative min amount" false (validate_trigger (trigger ~min_amount:(-1.) `Hit));
    check bool "a share of the health" true (validate_trigger (trigger ~min_amount_share:0.1 `DamageTaken));
    check bool "the whole health" true (validate_trigger (trigger ~min_amount_share:1. `DamageTaken));
    check bool "a share of zero" false (validate_trigger (trigger ~min_amount_share:0. `DamageTaken));
    check bool "a share above one" false (validate_trigger (trigger ~min_amount_share:1.5 `DamageTaken));
    check bool "negative max chain" false (validate_trigger (trigger ~max_chain:(-1) `Hit));
    List.iter
      (fun on -> check bool "a tick raises it: it may skip ticks" true (validate_trigger (trigger ~skip_ticks:true on)))
      [ `Hit; `DamageTaken; `Heal ];
    List.iter
      (fun on -> check bool "no tick raises it" false (validate_trigger (trigger ~skip_ticks:true on)))
      [ `Crit; `Kill; `Dodge; `CastStart; `Block ];
    check bool "repeats" true (validate_trigger (trigger ~repeats:2 `Kill));
    check bool "no repeat" true (validate_trigger (trigger ~repeats:0 `Kill));
    check bool "negative repeats" false (validate_trigger (trigger ~repeats:(-1) `Kill));
    check
      bool
      "repeats on a terminal trigger: it can never fire again"
      false
      (validate_trigger { (trigger ~repeats:2 `Kill) with terminal = Some true });
    check
      bool
      "no repeat on a terminal trigger"
      true
      (validate_trigger { (trigger ~repeats:0 `Kill) with terminal = Some true });
    check
      bool
      "repeats with max chain 0"
      true
      (validate_trigger (trigger ~repeats:2 ~max_chain:0 `Kill));
    check bool "no effects" false (validate_trigger (trigger ~effects:[] `Hit));
    let below = { (trigger `AllyBelow) with below_share = Some 0.2 } in
    check bool "cross a share" true (validate_trigger below);
    check bool "rescue heroes" true (validate_trigger { below with skip_summons = Some true });
    check bool "missing share" false (validate_trigger (trigger `AllyBelow));
    check bool "zero share" false (validate_trigger { below with below_share = Some 0. });
    check bool "wrong event" false (validate_trigger { below with on = `Hit });
    check bool "only summons may be drawn" false
      (validate_trigger { below with random_summon = Some true; effects = [hit_only; hit_only] });
    check bool "empty rotation" false (validate_trigger { below with in_turn = Some true });
    check bool "two gifts" true (validate_trigger { below with in_turn = Some true; effects = [hit_only; hit_only] });
    check bool "a reach" true (validate_trigger (trigger ~max_range:1.2 `Dodge));
    check bool "a reach of zero" true (validate_trigger (trigger ~max_range:0. `Dodge));
    check bool "a negative reach" false (validate_trigger (trigger ~max_range:(-1.) `Dodge));
    check bool "key too short" false (validate_trigger (trigger ~key:"ab" `Hit));
    check bool "key with a space" false (validate_trigger (trigger ~key:"on hit" `Hit));
    let status = make_entity_reference ~entity_type:`Status () in
    check
      bool
      "status filter on StatusApplied"
      true
      (validate_trigger (trigger ~status `StatusApplied));
    check
      bool
      "status filter on another event"
      false
      (validate_trigger (trigger ~status `Kill));
    check bool "min stacks with a status" true
      (validate_trigger (trigger ~status ~min_stacks:3 `StatusApplied));
    check bool "min stacks of one" true
      (validate_trigger (trigger ~status ~min_stacks:1 `StatusApplied));
    check bool "min stacks without a status" false
      (validate_trigger (trigger ~min_stacks:3 `StatusApplied));
    check bool "min stacks on another event" false
      (validate_trigger (trigger ~min_stacks:3 `Hit));
    check bool "min stacks of zero" false
      (validate_trigger (trigger ~status ~min_stacks:0 `StatusApplied));
    check bool "a Death hit at Selected (the corpse has no selected target)" false
      (validate_trigger (trigger `Death));
    let around_the_corpse =
      { hit_only with
        hit =
          Some
            { hit_effect with
              target_mechanic = `Circle { mechanic_type = `Circle; hit_count = 3; radius = 2.; inner = None; floor = None; most_hurt = None; siblings_only = None }
            }
      }
    in
    check bool "a Death hit in a circle" true
      (validate_trigger (trigger ~effects:[ around_the_corpse ] `Death))
  ;;

  let test_prefix_rules () =
    let open Data.Balance_t in
    let p = shipped_balance.prefix in
    let first = List.hd p.families and rest = List.tl p.families in
    let with_triggers weapon_triggers =
      { p with families = { first with weapon_triggers } :: rest }
    in
    let step pieces bonus : synergy_step = { pieces; bonus } in
    let valid per_piece steps = validate_prefix { p with synergy = { per_piece; steps } } in
    check bool "valid steps" true (valid 0. [step 2 0.; step 5 0.15]);
    check bool "negative per piece" false (valid (-0.1) []);
    List.iter (fun steps -> check bool "invalid steps" false (valid 0.03 steps))
      [[step 1 0.]; [step 2 (-0.1)]; [step 3 0.; step 3 0.]; [step 4 0.; step 2 0.]];
    let steps step_triggers = validate_prefix { p with families = { first with step_triggers } :: rest } in
    check bool "step event" false (steps [trigger `Kill]);
    check bool "duplicate step keys" false (steps [trigger `Hit; trigger `Crit]);
    List.iter (fun on -> check bool "kind filter" true (validate_trigger { (trigger on) with kind = Some `Fire }))
      [`Hit; `Crit; `Kill; `DamageTaken];
    List.iter (fun on -> check bool "unsupported kind filter" false (validate_trigger { (trigger on) with kind = Some `Fire }))
      [`Heal; `Dodge; `StatusApplied; `Death; `AllyDeath; `CastStart; `CastFinish; `Block];
    check bool "one per kind" true (validate_prefix p);
    check bool "missing" false (validate_prefix { p with families = rest });
    check bool "duplicate instead of another kind" false
      (validate_prefix { p with families = first :: first :: List.tl rest });
    check bool "below zero" false (validate_prefix { p with chance = { p.chance with rare = -0.1 } });
    check bool "above one" false (validate_prefix { p with chance = { p.chance with legendary = 1.1 } });
    check bool "hit and crit" true
      (validate_prefix (with_triggers [ trigger ~key:"a" `Hit; trigger ~key:"b" `Crit ]));
    check bool "duplicate key" false
      (validate_prefix (with_triggers [ trigger ~key:"a" `Hit; trigger ~key:"a" `Crit ]));
    check bool "kill" false (validate_prefix (with_triggers [ trigger `Kill ]))
  ;;

  let test_prefix_texts () =
    let open Data.Balance_t in
    let p = shipped_balance.prefix in
    let first = List.hd p.families and rest = List.tl p.families in
    let with_first f = { p with families = f first :: rest } in
    check bool "shipped texts" true (validate_prefix p);
    check bool "empty weapon text" false
      (validate_prefix (with_first (fun f -> { f with weapon_text = "" })));
    check bool "blank armour text" false
      (validate_prefix (with_first (fun f -> { f with armour_text = "  " })))
  ;;

  (* #551: an item's triggers each carry their card sentence; a status's, a skill's or a prefix's carry none *)
  let test_trigger_texts () =
    let said t = { t with Data.Trigger_t.text = Some "Blocking a blow roots the attacker in place." } in
    check bool "an item trigger with its sentence" true (validate_item_triggers (Some [ said (trigger `Block) ]));
    check bool "an item trigger without one" false (validate_item_triggers (Some [ trigger `Block ]));
    check bool "an item trigger with a blank one" false
      (validate_item_triggers (Some [ { (trigger `Block) with text = Some "  " } ]));
    check bool "an item without triggers" true (validate_item_triggers None);
    check bool "a status or skill trigger without one" true (validate_textless_triggers (Some [ trigger `Hit ]));
    check bool "a status or skill trigger with one" false
      (validate_textless_triggers (Some [ said (trigger `Hit) ]));
    let p = shipped_balance.prefix in
    let first = List.hd p.families and rest = List.tl p.families in
    check bool "a prefix trigger with one" false
      (validate_prefix
         { p with families = { first with weapon_triggers = [ said (trigger `Hit) ] } :: rest })
  ;;

  let test_validate_triggers () =
    check bool "none" true (validate_triggers None);
    check bool "empty" true (validate_triggers (Some []));
    check
      bool
      "distinct keys"
      true
      (validate_triggers (Some [ trigger ~key:"first" `Hit; trigger ~key:"second" `Crit ]));
    check
      bool
      "duplicate keys"
      false
      (validate_triggers (Some [ trigger ~key:"same" `Hit; trigger ~key:"same" `Crit ]))
  ;;

  (* fey-rs#901 *)
  let test_weapon_passives () =
    let weapon ?triggers passives = { Test_fixtures.minimal_weapon with passives; triggers } in
    let own = [ trigger ~own_basic_attack:true `Hit ] in
    List.iter
      (fun on ->
        let valid t = validate_weapon (weapon ~triggers:[ t ] None) in
        check bool "missing scope" false (valid (trigger on));
        check bool "all skills" true (valid (trigger ~own_basic_attack:false on));
        check bool "own attack" true (valid (trigger ~own_basic_attack:true on)))
      [ `Hit; `Crit; `Kill ];
    check bool "none" true (validate_weapon (weapon None));
    check bool "a fixed trigger alone" true (validate_weapon (weapon ~triggers:own None));
    check bool "one, carried always" true (validate_weapon (weapon (Some [ "votive" ])));
    check bool "three" true (validate_weapon (weapon (Some [ "soft-wax"; "last-flame"; "wax-thorn" ])));
    check bool "an empty list" false (validate_weapon (weapon (Some [])));
    check bool "a key twice" false (validate_weapon (weapon (Some [ "votive"; "votive" ])));
    check bool "beside a fixed trigger of its own" false (validate_weapon (weapon ~triggers:own (Some [ "votive" ])))
  ;;
end

let trigger_validation_tests =
  [ "validate_weapon_passives", `Quick, TriggerValidationTests.test_weapon_passives;
    ("prefix rules", `Quick, TriggerValidationTests.test_prefix_rules);
    ("prefix texts", `Quick, TriggerValidationTests.test_prefix_texts);
    ( "validate_trigger_effect",
      `Quick,
      TriggerValidationTests.test_validate_trigger_effect );
    ("a spread and an imbue", `Quick, TriggerValidationTests.test_validate_a_spread_and_an_imbue);
    ("the passives of the axes", `Quick, TriggerValidationTests.test_validate_the_passives_of_the_axes);
    ("the words of the common passives", `Quick, TriggerValidationTests.test_validate_the_words_of_the_common_passives);
    ("a summon and an echo", `Quick, TriggerValidationTests.test_validate_a_summon_and_an_echo);
    ("validate_passives", `Quick, TriggerValidationTests.test_validate_passives);
    ("a drain is a share of an application", `Quick, TriggerValidationTests.test_a_drain_is_a_share_of_an_application);
    ("a pulsed application is timed", `Quick, TriggerValidationTests.test_a_pulsed_application_is_timed);
    ("validate_patch", `Quick, TriggerValidationTests.test_validate_patch);
    ("validate_crossing_wave", `Quick, TriggerValidationTests.test_validate_crossing_wave);
    ("validate_closing_in", `Quick, TriggerValidationTests.test_validate_closing_in);
    ("validate_trigger", `Quick, TriggerValidationTests.test_validate_trigger);
    ("trigger texts", `Quick, TriggerValidationTests.test_trigger_texts);
    ("validate_triggers", `Quick, TriggerValidationTests.test_validate_triggers)
  ]
;;

let entity_validation_tests =
  [ ("create_id_from", `Quick, EntityValidationTests.test_create_id_from);
    ( "validate_entity_definition",
      `Quick,
      EntityValidationTests.test_validate_entity_definition );
    ( "validate_entity_reference",
      `Quick,
      EntityValidationTests.test_validate_entity_reference );
    ( "entity_reference_of_type",
      `Quick,
      EntityValidationTests.test_entity_reference_of_type );
    ( "entity_reference_of_type_if_some",
      `Quick,
      EntityValidationTests.test_entity_reference_of_type_if_some );
    ( "entity_reference_list_of_type",
      `Quick,
      EntityValidationTests.test_entity_reference_list_of_type );
    ( "validate_offered_items",
      `Quick,
      EntityValidationTests.test_validate_offered_items )
  ]
;;

let file_validation_tests =
  [ ("validate_file", `Quick, FileValidationTests.test_validate_file) ]
;;

(* Effect keys (vfx.atd) *)
module VfxKeyTests = struct
  let test_vfx_key () =
    let ok k = check bool k true (vfx_key k) in
    let bad k = check bool ("bad " ^ k) false (vfx_key k) in
    List.iter ok [ "fire/gather"; "frost/bolt-2"; "heal" ];
    List.iter bad [ ""; "/fire"; "fire/"; "fire//x"; "Fire/gather"; "fire gather"; "fire_x" ]
  ;;

  let test_vfx_key_if_some () =
    check bool "none" true (vfx_key_if_some None);
    check bool "some ok" true (vfx_key_if_some (Some "a/b"));
    check bool "some bad" false (vfx_key_if_some (Some "A"))
  ;;
end

let vfx_key_tests =
  [ ("vfx_key", `Quick, VfxKeyTests.test_vfx_key);
    ("vfx_key_if_some", `Quick, VfxKeyTests.test_vfx_key_if_some)
  ]
;;

(* Stat clamps and conversions (stat.atd) *)
module StatRulesTests = struct
  let clamp min max : Data.Stat_t.stat_clamp = { min; max }

  let test_clamp_bounds () =
    check bool "min below max" true (validate_stat_clamp (clamp (Some 0.) (Some 1.)));
    check bool "min equals max" true (validate_stat_clamp (clamp (Some 1.) (Some 1.)));
    check bool "min above max" false (validate_stat_clamp (clamp (Some 1.) (Some 0.)));
    check bool "open max" true (validate_stat_clamp (clamp (Some 1.) None));
    check bool "open min" true (validate_stat_clamp (clamp None (Some 0.9)));
    check bool "both open" true (validate_stat_clamp (clamp None None))
  ;;

  let test_display_decimals () =
    check bool "0 decimals" true (stat_decimals 0);
    check bool "4 decimals" true (stat_decimals 4);
    check bool "negative decimals" false (stat_decimals (-1));
    check bool "too many decimals" false (stat_decimals 5)
  ;;

  let test_display_scale () =
    check bool "absent" true (stat_scale None);
    check bool "positive" true (stat_scale (Some 3.));
    check bool "zero" false (stat_scale (Some 0.));
    check bool "negative" false (stat_scale (Some (-1.)))
  ;;

  let stat_json display =
    Printf.sprintf
      {|{"metadata":{"title":"T","description":""},"color":{"r":0.5,"g":0.5,"b":0.5,"a":1.0},"type":"Vit"%s}|}
      display
  ;;

  let test_display_round_trips () =
    let parsed =
      Data.Stat_j.stat_of_string
        (stat_json
           {|,"display":{"format":"Change","decimals":0,"unit":"","lower_is_better":true,"label":"Damage taken"}|})
    in
    check bool "format" true (parsed.display.format = `Change);
    check bool "lower is better" true parsed.display.lower_is_better;
    check bool "label" true (parsed.display.label = Some "Damage taken");
    check bool "round trip" true (Data.Stat_j.stat_of_string (Data.Stat_j.string_of_stat parsed) = parsed)
  ;;

  let test_stat_without_display_is_rejected () =
    check bool "rejected" true
      (match Data.Stat_j.stat_of_string (stat_json "") with
       | _ -> false
       | exception _ -> true)
  ;;

  let test_conversion_attribute () =
    List.iter (fun a -> check bool "attribute" true (stat_attribute a)) [ `Vit; `Str; `Int; `Dex ];
    List.iter (fun a -> check bool "not an attribute" false (stat_attribute a)) [ `Armor; `Health ]
  ;;
end

let stat_rules_tests =
  [ ("clamp bounds", `Quick, StatRulesTests.test_clamp_bounds);
    ("display decimals", `Quick, StatRulesTests.test_display_decimals);
    ("display scale", `Quick, StatRulesTests.test_display_scale);
    ("display round trips", `Quick, StatRulesTests.test_display_round_trips);
    ("stat without display is rejected", `Quick, StatRulesTests.test_stat_without_display_is_rejected);
    ("conversion attribute", `Quick, StatRulesTests.test_conversion_attribute)
  ]
;;

(* Main test runner *)
let () =
  let all_tests =
    [ ("Basic Validation", basic_validation_tests);
      ("Hero Look Validation", hero_look_tests);
      ("String Validation", string_validation_tests);
      ("Geometry Validation", geometry_validation_tests);
      ("Range Validation", range_validation_tests);
      ("List Validation", list_validation_tests);
      ("Spawn Validation", spawn_validation_tests);
      ("Quest Node Id Validation", quest_node_id_validation_tests);
      ("Summon Control Validation", summon_control_validation_tests);
      ("Projectile Kind Validation", projectile_kind_validation_tests);
      ("Move Node Validation", move_node_validation_tests);
      ("Interrupt Node Validation", interrupt_node_validation_tests);
      ("Obstacle Validation", obstacle_validation_tests);
      ("Gate Validation", gate_validation_tests);
      ("Ground Validation", ground_validation_tests);
      ("Presentation Validation", presentation_validation_tests);
      ("Revive Hit Validation", revive_hit_validation_tests);
      ("Channel Validation", channel_validation_tests);
      ("Status Dispel Validation", status_dispel_validation_tests);
      ("Enrage Validation", enrage_validation_tests);
      ("Pack Trait Validation", pack_trait_validation_tests);
      ("Curse Validation", curse_validation_tests);
      ("Cone And Burst Validation", cone_and_burst_validation_tests);
      ("Damage Kind Validation", damage_kind_validation_tests);
      ("Nest Validation", nest_validation_tests);
      ("Wildlife Validation", wildlife_validation_tests);
      ("Maze Traps Validation", maze_traps_validation_tests);
      ("Level Growth Validation", level_growth_validation_tests);
      ("Body Radius Validation", body_radius_validation_tests);
      ("Drop Validation", drop_validation_tests);
      ("Merchant Keeper Validation", merchant_keeper_tests);
      ("Block Validation", block_validation_tests);
      ("Chest Validation", chest_tests);
      ("Trigger Validation", trigger_validation_tests);
      ("Entity Validation", entity_validation_tests);
      ("File Validation", file_validation_tests);
      ("Vfx Key Validation", vfx_key_tests);
      ("Achievement Validation", achievement_validation_tests);
      ("Stat Rules Validation", stat_rules_tests);
      ("Stage lighting", stage_lighting_tests);
      ("Poured stage", stage_pour_tests);
      ("Faction Relations", [ ("invalid pairs", `Quick, test_faction_relation_validation) ]);
      ( "Balance tuning",
        [ ("the shipped numbers", `Quick, test_balance_tuning_accepts_the_shipped_numbers);
          ("a number not above 0", `Quick, test_balance_tuning_refuses_a_number_not_above_zero);
          ("no points per level", `Quick, test_balance_tuning_refuses_no_points_per_level);
          ("a share above 1", `Quick, test_balance_tuning_refuses_a_share_above_one);
          ("a cooldown cut cap above 1", `Quick, test_balance_tuning_refuses_a_cooldown_cut_cap_above_one);
          ("a book chance outside [0, 1]", `Quick, test_balance_loot_refuses_a_book_chance_outside_zero_one);
          ("no pick options", `Quick, test_balance_loot_refuses_no_pick_options);
          ("a loot range not above 0", `Quick, test_balance_loot_refuses_a_loot_range_not_above_zero);
          ("no flask charges", `Quick, test_balance_survival_refuses_no_flask_charges);
          ("a survival fraction outside (0, 1]", `Quick, test_balance_survival_refuses_a_fraction_outside_zero_one);
          ("a survival duration not above 0", `Quick, test_balance_survival_refuses_a_duration_not_above_zero);
          ("a combat cap outside (0, 1)", `Quick, test_balance_combat_refuses_a_cap_outside_zero_one);
          ("a combat rate not above 0", `Quick, test_balance_combat_refuses_a_rate_not_above_zero);
          ("attack speed limits out of order", `Quick, test_balance_combat_refuses_attack_speed_limits_out_of_order);
          ("a diminishing window not above 0", `Quick, test_balance_combat_refuses_a_diminishing_window_not_above_zero);
          ("no trap out", `Quick, test_balance_combat_refuses_no_trap);
          ("the moved rules out of range", `Quick, test_balance_refuses_the_moved_rules_out_of_range);
          ("quest rules not above 0", `Quick, test_balance_refuses_quest_rules_not_above_zero);
          ("an interact reach not above 0", `Quick, test_balance_refuses_an_interact_reach_not_above_zero);
          ("a reference hit not above 0", `Quick, test_balance_refuses_a_reference_hit_not_above_zero);
          ("bad diminishing steps", `Quick, test_balance_combat_refuses_bad_diminishing_steps);
          ("a delirium chance outside [0, 1]", `Quick, test_balance_delirium_refuses_a_chance_outside_zero_one);
          ("a strong unease below one point", `Quick, test_balance_delirium_refuses_a_strong_unease_below_one_point);
          ("the sacrifice shrine's chances sum to 1 at most", `Quick, test_balance_sacrifice_shrine_chances_sum_to_one_at_most)
        ] );
    ]
  in
  run "Validation Module Tests" all_tests
;;
