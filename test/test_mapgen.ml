(* Map generation data contract: the static spec checks (a port of the Rust generator's `spec_problems`,
   `quest::demands` and `quest::apply_demands`) and the stage / anchor / prefab rules of the dataset. *)

open Alcotest
open Gamedata
open Test_fixtures
module G = Data.Generator_t

let reference entity_type key : Data.Common_t.entity_reference =
  let type_name = Data.Entity_util.string_of_entity_type entity_type in
  { owner = "ownr";
    entity_type;
    key;
    version = 1;
    id = Printf.sprintf "ownr:%s:%s:1" type_name key
  }
;;

let nest = reference `RoomPrefab "CryptHollowNest"
let shrine = reference `RoomPrefab "CryptOssuaryShrine"
let forest_glade = reference `RoomPrefab "ForestGlade"

let chest_nest = reference `RoomPrefab "CryptChestNest"

let prefab (r : Data.Common_t.entity_reference) : (G.generator_kind * G.anchor_slot list) option =
  if r = nest
  then Some (`Crypt, [ `BossSpawn ])
  else if r = shrine
  then Some (`Crypt, [ `Shrine ])
  else if r = chest_nest
  then Some (`Crypt, [ `BossSpawn; `Chest ])
  else if r = forest_glade
  then Some (`Forest, [])
  else None
;;

let requirement ?(hard = true) ?placement ?path ?min_spacing ?prefab ?tags role min max size
  : G.room_requirement
  =
  { role;
    min;
    max;
    hard = (if hard then None else Some false);
    size;
    placement;
    path;
    min_spacing;
    prefab;
    tags;
    weight = None
  }
;;

let guard_tags : G.room_tags = { max_enemies = None; torches = None; min_exits = None; guard = Some true }

let placement ?(farthest = false) ?(min_depth = 0) ?(chokepoint = false) () : G.room_placement =
  { farthest = (if farthest then Some true else None);
    min_depth = (if min_depth = 0 then None else Some min_depth);
    chokepoint = (if chokepoint then Some true else None)
  }
;;

let range min max : Data.Common_t.int_range = { min; max }

(* The shipped crypt spec *)
let crypt : G.generator_spec =
  { generator = `Crypt;
    version = 1;
    requirements =
      [ requirement `Entrance 1 1 `Medium;
        requirement
          `Boss
          1
          1
          `Huge
          ~path:`MainPath
          ~placement:(placement ~farthest:true ~min_depth:5 ())
          ~prefab:nest;
        requirement
          `Rest
          1
          2
          `Medium
          ~path:`MainPath
          ~placement:(placement ~min_depth:2 ())
          ~min_spacing:3;
        requirement
          `Ambush
          2
          2
          `Medium
          ~path:`MainPath
          ~placement:(placement ~min_depth:1 ~chokepoint:true ());
        requirement
          `Treasure
          1
          1
          `Small
          ~hard:false
          ~path:`Branch
          ~placement:(placement ~min_depth:3 ());
        requirement `Combat 3 6 `Large ~path:`Any
      ];
    connections =
      { main_path = range 8 10; loops = range 1 2; maze = None; dead_ends = true; branch_len = range 1 2; branch_slack = None };
    forbidden_adjacent = Some [ { a = `Rest; b = `Boss }; { a = `Entrance; b = `Ambush } ];
    nests_apart = None;
    pinned = Some [ { prefab = shrine; role = `Rest } ];
    party_size = Some 4;
    corridor_width = Some 8.0;
    corridor_body_class = None;
    fill = `Combat;
    healing_shrines = 2;
    slot_rooms = None;
    max_attempts = Some 64;
    candidates = Some 3;
    par = None;
    gates = None;
    sewer = None;
    maze = None;
    water = None;
    wildlife = None;
  }
;;

let problems spec = Mapgen_check.spec_problems ~prefab spec

let has_problem ~substring spec =
  List.exists (fun m -> Base.String.is_substring m ~substring) (problems spec)
;;

let with_requirements f = { crypt with requirements = f crypt.requirements }
let replace_role role r = List.map (fun (x : G.room_requirement) -> if x.role = role then r else x)

let test_the_shipped_crypt_has_no_problems () =
  check (list string) "no problems" [] (problems crypt)
;;

let test_an_infeasible_spec_lists_every_problem () =
  (* the boss cannot be deeper than the longest main path *)
  let deep =
    with_requirements
      (replace_role
         `Boss
         (requirement
            `Boss
            1
            1
            `Huge
            ~path:`MainPath
            ~placement:(placement ~farthest:true ~min_depth:12 ())))
  in
  check bool "boss too deep" true (has_problem ~substring:"must be at depth >= 12" deep);
  (* nine ambushes on a main path of at most ten rooms *)
  let crowded =
    with_requirements
      (replace_role
         `Ambush
         (requirement
            `Ambush
            9
            9
            `Medium
            ~path:`MainPath
            ~placement:(placement ~chokepoint:true ())))
  in
  check
    bool
    "main path overfull"
    true
    (has_problem ~substring:"the main path needs" crowded);
  (* a short main path *)
  let short = { crypt with connections = { crypt.connections with main_path = range 1 3 } } in
  check bool "main path under 2" true (has_problem ~substring:"at least 2 rooms" short);
  (* min above max, a loop range upside down *)
  let reversed =
    { (with_requirements (replace_role `Combat (requirement `Combat 5 2 `Large))) with
      connections = { crypt.connections with loops = range 3 1 }
    }
  in
  check bool "min > max" true (has_problem ~substring:"combat: min 5 > max 2" reversed);
  check bool "loops" true (has_problem ~substring:"loops [3, 1]: min > max" reversed)
;;

let test_prefabs_must_exist_and_match_the_generator () =
  let unknown = { crypt with pinned = Some [ { prefab = reference `RoomPrefab "Nope"; role = `Rest } ] } in
  check bool "unknown prefab" true (has_problem ~substring:"unknown prefab Nope" unknown);
  let wrong_kind =
    with_requirements
      (replace_role
         `Boss
         (requirement
            `Boss
            1
            1
            `Huge
            ~path:`MainPath
            ~placement:(placement ~farthest:true ~min_depth:5 ())
            ~prefab:forest_glade))
  in
  check
    bool
    "forest prefab in a crypt"
    true
    (has_problem ~substring:"prefab ForestGlade is not a Crypt prefab" wrong_kind)
;;

let test_impossible_pins_are_refused () =
  let no_room =
    { crypt with
      pinned = Some [ { prefab = shrine; role = `Objective } ]
    }
  in
  check
    bool
    "a pin for a role no requirement makes"
    true
    (has_problem ~substring:"needs a objective room" no_room)
;;

let test_par_must_not_be_upside_down () =
  check
    bool
    "par upside down"
    true
    (has_problem
       ~substring:"par boss_path"
       { crypt with par = Some { boss_path = { min = 200.; max = 150. }; tour = None } })
;;

(* ---- quest demands ---- *)

let anchor_ref key = reference `Anchor key
let character = minimal_character_reference

let spawn_node_with_character id anchor character : Data.Quest_t.quest_node_internal =
  `Action
    { Data.Quest_t.node_type = `Action;
      id;
      name = "spawn";
      action =
        `Spawn
          { Data.Quest_t.action_type = `Spawn;
            spawn =
              { Data.Spawn_t.spawn_count = 1;
                character;
                anchor;
                target_adventurer_on_spawn = false;
                tier_adds = None;
                assault = None
              }
          }
    }
;;

let spawn_node id anchor = spawn_node_with_character id anchor character
;;

let quest_of children : Data.Quest_t.quest =
  { minimal_quest with
    stage = reference `Stage "GenStage";
    root =
      `Parallel
        { Data.Quest_t.node_type = `Parallel;
          id = 100;
          name = "all";
          children
        }
  }
;;

let binding slot ordinal : G.anchor_binding =
  { slot; ordinal = (if ordinal = 0 then None else Some ordinal); every = None; min_count = None }
;;

let id_of key = (anchor_ref key).id

let test_demands_count_slots_by_ordinal () =
  let quest =
    quest_of
      [ spawn_node 1 (anchor_ref "Pack0");
        spawn_node 2 (anchor_ref "Pack2");
        spawn_node 3 (anchor_ref "Boss")
      ]
  in
  let bindings =
    [ id_of "Pack0", binding `PackSpawn 0;
      id_of "Pack2", binding `PackSpawn 2;
      id_of "Boss", binding `BossSpawn 0
    ]
  in
  match Mapgen_check.demands quest bindings with
  | Error _ -> fail "every anchor is bound"
  | Ok demands ->
    check
      (list (pair string int))
      "pack spawns count up to the highest ordinal"
      [ "PackSpawn", 3; "BossSpawn", 1 ]
      (List.map
         (fun ({ slot; count; _ } : Mapgen_check.slot_demand) ->
           ( Base.String.strip
               ~drop:(fun c -> c = '"')
               (Data.Generator_j.string_of_anchor_slot slot),
             count ))
         demands)
;;

let test_unbound_anchors_are_reported () =
  let quest = quest_of [ spawn_node 1 (anchor_ref "Loose") ] in
  match Mapgen_check.demands quest [] with
  | Error [ id ] -> check string "the unbound anchor" (id_of "Loose") id
  | _ -> fail "expected one unbound anchor"
;;

let test_lit_at_least_anchors_are_reported_when_unbound () =
  let anchor = anchor_ref "LooseLit" in
  let objective =
    `Objective
      { minimal_quest_objective_node with
        name = "lit";
        condition =
          `LitAtLeast
            { Data.Quest_t.condition_type = `LitAtLeast; anchors = [ anchor ]; amount = 1 }
      }
  in
  let quest = quest_of [ objective ] in
  match Mapgen_check.demands quest [] with
  | Error [ id ] -> check string "the unbound lit anchor" anchor.id id
  | _ -> fail "expected LitAtLeast's missing stage anchor"
;;

let test_demands_raise_the_requirements () =
  let demands : Mapgen_check.slot_demand list =
    [ { slot = `PackSpawn; count = 7; optional = false };
      { slot = `Shrine; count = 1; optional = true };
      { slot = `Chest; count = 2; optional = true };
      { slot = `PlayerSpawn; count = 1; optional = false }
    ]
  in
  let raised = Mapgen_check.apply_demands crypt demands in
  let find role = List.find (fun (r : G.room_requirement) -> r.role = role) raised.requirements in
  (* combat 3 + ambush 2 hard rooms already cover 5 packs: 2 more combat rooms *)
  check int "combat raised by what is missing" 5 (find `Combat).min;
  check bool "combat 5 <= max 6" true ((find `Combat).max >= 5);
  (* the shrine requirement already has a hard room: untouched *)
  check bool "rest not on a branch" true ((find `Rest).path = Some `MainPath);
  (* the soft treasure room becomes hard, two of them, on a branch *)
  let treasure = find `Treasure in
  check int "treasure min" 2 treasure.min;
  check int "treasure max" 2 treasure.max;
  check bool "treasure hard" true (Mapgen_check.hard treasure);
  check bool "treasure on a branch" true (treasure.path = Some `Branch);
  (* a role no requirement has yet gets one *)
  let objective =
    Mapgen_check.apply_demands
      crypt
      [ { slot = `ObjectiveZone; count = 1; optional = true } ]
  in
  let added = List.nth objective.requirements (List.length crypt.requirements) in
  check bool "objective room added" true (added.role = `Objective && added.path = Some `Branch)
;;

(* a chest a prefab puts in the combat rooms is counted in the combat rooms only; packs count every pack room *)
let test_a_prefab_chest_demand_counts_its_role_only () =
  let spec = { crypt with slot_rooms = Some [ { G.slot = `Chest; role = Some `Combat } ] } in
  let find (s : G.generator_spec) role =
    List.find (fun (r : G.room_requirement) -> r.role = role) s.requirements
  in
  check (pair int int) "3 combat and 2 ambush rooms" (3, 2) ((find spec `Combat).min, (find spec `Ambush).min);
  let chests = Mapgen_check.apply_demands spec [ { slot = `Chest; count = 4; optional = false } ] in
  check int "three combat rooms hold three chests: one more" 4 (find chests `Combat).min;
  let packs = Mapgen_check.apply_demands spec [ { slot = `PackSpawn; count = 5; optional = false } ] in
  check bool "3 combat + 2 ambush rooms hold 5 packs" true (packs.requirements = spec.requirements)
;;

(* a forest's nest has a pack guarding it, so objective rooms count as pack places *)
let test_a_guarded_room_holds_a_pack () =
  let forest guard : G.generator_spec =
    { crypt with
      generator = `Forest;
      requirements =
        [ requirement `Combat 2 2 `Large;
          requirement `Objective 3 3 `Large ~path:`Branch ?tags:(if guard then Some guard_tags else None)
        ]
    }
  in
  let demand = [ { Mapgen_check.slot = `PackSpawn; count = 5; optional = false } ] in
  let guarded = forest true in
  let raised = Mapgen_check.apply_demands guarded demand in
  check bool "2 combat rooms + 3 guarded nests hold 5 packs" true (raised.requirements = guarded.requirements);
  let raised = Mapgen_check.apply_demands (forest false) demand in
  let combat = List.find (fun (r : G.room_requirement) -> r.role = `Combat) raised.requirements in
  check int "unguarded objective rooms hold no pack: combat raised" 5 combat.min
;;

let test_only_a_forest_places_guard_packs () =
  let guarded = with_requirements (List.map (fun r -> { r with G.tags = Some guard_tags })) in
  check bool "a crypt" true (has_problem ~substring:"only a Forest generator places guard packs" guarded);
  check bool "a forest" false
    (has_problem ~substring:"guard packs" { guarded with generator = `Forest })
;;

let test_slot_rooms_are_checked () =
  let shrine_none : G.slot_room = { slot = `Shrine; role = None } in
  let chest_boss : G.slot_room = { slot = `Chest; role = Some `Boss } in
  check bool "a slot twice" true
    (has_problem ~substring:"names a slot twice" { crypt with slot_rooms = Some [ chest_boss; chest_boss ] });
  check bool "a crypt's builder places no slot" true
    (has_problem ~substring:"only a Swamp's Shrine" { crypt with slot_rooms = Some [ shrine_none ] });
  check bool "a swamp must list its shrine" true
    (has_problem ~substring:"a Swamp places its shrine itself" { crypt with generator = `Swamp });
  check bool "a swamp that lists it" false
    (has_problem ~substring:"shrine" { crypt with generator = `Swamp; slot_rooms = Some [ shrine_none ] })
;;

let test_a_trail_demand_asks_for_no_room () =
  let raised =
    Mapgen_check.apply_demands
      crypt
      [ { slot = `TrailSpawn; count = 5; optional = false } ]
  in
  check bool "requirements unchanged" true (raised.requirements = crypt.requirements)
;;

let test_water_and_cocoon_demands_ask_for_no_room () =
  let raised =
    Mapgen_check.apply_demands
      crypt
      [ { slot = `WaterSpawn; count = 8; optional = false };
        { slot = `Cocoon; count = 3; optional = false }
      ]
  in
  check bool "requirements unchanged" true (raised.requirements = crypt.requirements)
;;

(* the monsters that guard a chest stand in its Treasure room, so naming their anchor asks for that room *)
let test_a_chest_guard_demand_asks_for_a_treasure_room () =
  let raised =
    Mapgen_check.apply_demands crypt [ { slot = `ChestGuard; count = 1; optional = false } ]
  in
  let treasure =
    List.find (fun (r : G.room_requirement) -> r.role = `Treasure) raised.requirements
  in
  check bool "the soft treasure room becomes hard" true (Mapgen_check.hard treasure);
  check int "one of them" 1 treasure.min
;;

let test_lever_and_gate_pack_demands_ask_for_no_room () =
  let raised =
    Mapgen_check.apply_demands
      crypt
      [ { slot = `Lever; count = 2; optional = false };
        { slot = `GatePack; count = 1; optional = false }
      ]
  in
  check bool "requirements unchanged" true (raised.requirements = crypt.requirements)
;;

let gates_of_crypt : G.gate_rules =
  { shortcuts = true;
    locked =
      Some
        { wake =
            [ { Data.Spawn_t.spawn_count = 2;
                character;
                anchor = anchor_ref "GatePack";
                target_adventurer_on_spawn = false;
                tier_adds = None;
                assault = None
              }
            ]
        }
  }
;;

let test_only_a_crypt_places_gates () =
  check
    bool
    "a crypt may"
    false
    (has_problem ~substring:"gates" { crypt with gates = Some gates_of_crypt });
  check
    bool
    "a forest may not"
    true
    (has_problem ~substring:"only a Crypt generator places gates"
       { crypt with generator = `Forest; gates = Some gates_of_crypt })
;;

let test_a_sewer_is_a_crypt_with_a_sluice_and_fords () =
  let sewer : G.water_rules option =
    Some
      { effects =
          [ { G.status = reference `Status "Poison";
              who = `Walkers;
              period = 1.;
              durations = [];
              magnitude = 1.;
              path_cost = None
            }
          ]
      }
  in
  check
    bool
    "no sluice"
    true
    (has_problem ~substring:"a sewer has a locked gate" { crypt with sewer });
  let sluice = { gates_of_crypt with shortcuts = false } in
  check
    bool
    "sluice and fords"
    false
    (has_problem ~substring:"sewer" { crypt with sewer; gates = Some sluice });
  check
    bool
    "shortcuts"
    true
    (has_problem ~substring:"a sewer has a locked gate" { crypt with sewer; gates = Some gates_of_crypt });
  check
    bool
    "forest"
    true
    (has_problem ~substring:"only a Crypt generator is a sewer" { crypt with sewer; generator = `Forest })
;;

(* A maze spec modelled on TheMaze: the entrance, the centre and the combat chambers only *)
let maze_spec : G.generator_spec =
  { crypt with
    requirements =
      [ requirement `Entrance 1 1 `Small; requirement `Boss 1 1 `Small; requirement `Combat 4 5 `Small ];
    gates = None;
    pinned = None;
    maze = Some { cells = 17; chamber = 3; centre = 5; loops = 0.15; loop_span = 10; dead_ends = range 15 25; patrol_circuits = 2; traps = None };
    slot_rooms = Some [ { slot = `Chest; role = Some `Boss }; { slot = `ChestGuard; role = Some `Boss } ]
  }
;;

let test_a_maze_is_a_crypt_without_sewer_or_gates () =
  check (list string) "a crypt maze" [] (problems maze_spec);
  check
    bool
    "gates"
    true
    (has_problem ~substring:"a maze has no sewer and no gates" { maze_spec with gates = Some gates_of_crypt });
  check
    bool
    "forest"
    true
    (has_problem ~substring:"only a Crypt generator is a maze" { maze_spec with generator = `Forest })
;;

(* a maze holds the entrance, the centre (the boss's) and combat chambers, one entrance and one centre *)
let test_a_maze_holds_only_its_entrance_centre_and_combat_rooms () =
  let with_req r = { maze_spec with requirements = maze_spec.requirements @ [ r ] } in
  check
    bool
    "rest"
    true
    (has_problem ~substring:"a maze has no rest room" (with_req (requirement `Rest 1 1 `Small)));
  check
    bool
    "two boss rooms"
    true
    (has_problem
       ~substring:"a maze has exactly one boss room"
       { maze_spec with requirements = replace_role `Boss (requirement `Boss 1 2 `Small) maze_spec.requirements })
;;

(* TheMazeQuest's demands on TheMaze: the chest and its guard stand in the maze's centre, so they ask for the boss's
   room and no treasure room (fey_core quest::role_of) *)
let test_the_maze_quest_asks_for_no_treasure_room () =
  let demands : Mapgen_check.slot_demand list =
    [ { slot = `PackSpawn; count = 4; optional = false };
      { slot = `BossSpawn; count = 1; optional = false };
      { slot = `ExitPortal; count = 1; optional = false };
      { slot = `Chest; count = 1; optional = false };
      { slot = `ChestGuard; count = 1; optional = false }
    ]
  in
  let raised = Mapgen_check.apply_demands maze_spec demands in
  check
    bool
    "no treasure room"
    false
    (List.exists (fun (r : G.room_requirement) -> r.role = `Treasure) raised.requirements);
  check (list string) "still a maze" [] (problems raised);
  let raised = Mapgen_check.apply_demands { maze_spec with slot_rooms = None } demands in
  check
    bool
    "without its slot rooms the chest asks for a treasure room"
    true
    (List.exists (fun (r : G.room_requirement) -> r.role = `Treasure) raised.requirements)
;;

(* fey-rs#791: a guard is for a room whose role has no pack of its own (a forest's combat or ambush room would lay
   a second pack spawn of the same name); a guarded objective is the one pack of its room *)
let test_a_guard_on_a_room_with_its_own_pack_is_refused () =
  let forest role : G.generator_spec =
    { crypt with
      generator = `Forest;
      pinned = None;
      requirements =
        [ requirement `Entrance 1 1 `Medium;
          requirement `Boss 1 1 `Huge ~path:`MainPath ~placement:(placement ~farthest:true ());
          requirement role 1 1 `Large ~tags:guard_tags
        ]
    }
  in
  check (list string) "a guarded objective" [] (problems (forest `Objective));
  check bool "a guarded combat room" true
    (List.mem "combat rooms have their own pack: guard is for a room without one" (problems (forest `Combat)));
  check bool "a guarded ambush room" true
    (List.mem "ambush rooms have their own pack: guard is for a room without one" (problems (forest `Ambush)))
;;

(* fey-rs#791: a slot_rooms entry holds only where every room of its role holds the slot *)
let test_slot_rooms_name_a_role_whose_every_room_holds_the_slot () =
  let chest_boss : G.slot_room = { slot = `Chest; role = Some `Boss } in
  let refused = "slot_rooms: not every boss room of this generator holds a Chest" in
  let plain = { crypt with slot_rooms = Some [ chest_boss ] } in
  check bool "a plain crypt's boss room has no chest" true (List.mem refused (problems plain));
  let prefabbed =
    { plain with
      requirements =
        List.map
          (fun (r : G.room_requirement) -> if r.role = `Boss then { r with prefab = Some chest_nest } else r)
          plain.requirements
    }
  in
  check (list string) "every boss requirement names a prefab with a chest" [] (problems prefabbed);
  let pinned = { plain with pinned = Some [ { prefab = chest_nest; role = `Boss } ] } in
  check bool "a pin puts the chest on one room only" true (List.mem refused (problems pinned));
  check bool "a shrine in a combat room" true
    (List.mem
       "slot_rooms: not every combat room of this generator holds a Shrine"
       (problems { crypt with slot_rooms = Some [ { slot = `Shrine; role = Some `Combat } ] }));
  check (list string) "a maze's centre holds its chest" [] (problems maze_spec);
  check bool "a crypt's treasure room holds its chest" false
    (has_problem ~substring:"slot_rooms" { crypt with slot_rooms = Some [ { slot = `Chest; role = Some `Treasure } ] })
;;

(* a swamp's shrine stands on the boss island, so a swamp quest's shrine asks for no rest room *)
let test_a_swamp_shrine_asks_for_no_rest_room () =
  let swamp =
    { crypt with
      generator = `Swamp;
      requirements = [ requirement `Entrance 1 1 `Medium ];
      slot_rooms = Some [ { slot = `Shrine; role = None } ]
    }
  in
  let demand : Mapgen_check.slot_demand list = [ { slot = `Shrine; count = 1; optional = false } ] in
  let rest (spec : G.generator_spec) = List.exists (fun (r : G.room_requirement) -> r.role = `Rest) spec.requirements in
  check bool "no rest room" false (rest (Mapgen_check.apply_demands swamp demand));
  check bool "the default asks for a rest room" true (rest (Mapgen_check.apply_demands { swamp with slot_rooms = None } demand))
;;

let test_only_a_forest_or_a_swamp_has_water_rules () =
  let water : G.water_rules option =
    Some
      { effects =
          [ { G.status = reference `Status "Mired";
              who = `Walkers;
              period = 1.;
              durations = [];
              magnitude = 0.;
              path_cost = Some 1.
            }
          ]
      }
  in
  check bool "a swamp" false (has_problem ~substring:"water rules" { crypt with water; generator = `Swamp });
  check bool "a forest" false (has_problem ~substring:"water rules" { crypt with water; generator = `Forest });
  check bool "a crypt" true (has_problem ~substring:"only a Forest or a Swamp generator has water rules" { crypt with water })
;;

let test_only_a_forest_has_wildlife_rules () =
  let wildlife : G.wildlife_rules option = Some { open_clearance = 16.5 } in
  check bool "a forest" false (has_problem ~substring:"wildlife rules" { crypt with wildlife; generator = `Forest });
  check bool "a crypt" true (has_problem ~substring:"only a Forest generator has wildlife rules" { crypt with wildlife });
  check bool "a swamp" true (has_problem ~substring:"wildlife rules" { crypt with wildlife; generator = `Swamp })
;;

(* ---- dataset rules ---- *)

let anchor_definition key binding : Data.Entity_t.entity_definition_internal =
  `Anchor
    { Data.Entity_t.owner = "ownr";
      entity_type = `Anchor;
      key;
      version = 1;
      id = (anchor_ref key).id;
      entity =
        `Portal
          { Data.Anchor_t.anchor_type = `Portal;
            metadata = minimal_metadata;
            transform = minimal_transform;
            binding
          }
    }
;;

let lamp_definition key binding : Data.Entity_t.entity_definition_internal =
  `Anchor
    { Data.Entity_t.owner = "ownr";
      entity_type = `Anchor;
      key;
      version = 1;
      id = (anchor_ref key).id;
      entity =
        `LampPost
          { Data.Anchor_t.anchor_type = `LampPost;
            metadata = minimal_metadata;
            transform = minimal_transform;
            binding;
            model = "Lamp";
            body = None
          }
    }
;;

let shrine_definition key binding : Data.Entity_t.entity_definition_internal =
  `Anchor
    { Data.Entity_t.owner = "ownr";
      entity_type = `Anchor;
      key;
      version = 1;
      id = (anchor_ref key).id;
      entity =
        `HealingShrine
          { Data.Anchor_t.anchor_type = `HealingShrine;
            body = None;
            metadata = minimal_metadata;
            transform = minimal_transform;
            binding;
            model = "Shrine";
            price = 20
          }
    }
;;

let sacrifice_definition key binding : Data.Entity_t.entity_definition_internal =
  `Anchor
    { Data.Entity_t.owner = "ownr";
      entity_type = `Anchor;
      key;
      version = 1;
      id = (anchor_ref key).id;
      entity =
        `SacrificeShrine
          { Data.Anchor_t.anchor_type = `SacrificeShrine;
            body = None;
            metadata = minimal_metadata;
            transform = minimal_transform;
            binding;
            model = "Obelisk"
          }
    }
;;

let lever_definition key binding : Data.Entity_t.entity_definition_internal =
  `Anchor
    { Data.Entity_t.owner = "ownr";
      entity_type = `Anchor;
      key;
      version = 1;
      id = (anchor_ref key).id;
      entity =
        `Lever
          { Data.Anchor_t.anchor_type = `Lever;
            body = None;
            metadata = minimal_metadata;
            transform = minimal_transform;
            binding;
            model = "Lever"
          }
    }
;;

let chest_definition key guard binding : Data.Entity_t.entity_definition_internal =
  `Anchor
    { Data.Entity_t.owner = "ownr";
      entity_type = `Anchor;
      key;
      version = 1;
      id = (anchor_ref key).id;
      entity =
        `Chest
          { Data.Anchor_t.anchor_type = `Chest;
            body = None;
            metadata = minimal_metadata;
            transform = minimal_transform;
            binding;
            model = "Chest";
            min_quality = `Uncommon;
            guard = anchor_ref guard
          }
    }
;;

let prefab_definition key prefab_id generator : Data.Entity_t.entity_definition_internal =
  `RoomPrefab
    { Data.Entity_t.owner = "ownr";
      entity_type = `RoomPrefab;
      key;
      version = 1;
      id = (reference `RoomPrefab key).id;
      entity = { minimal_room_prefab with prefab_id; generator }
    }
;;

let stage_definition anchors generator : Data.Entity_t.entity_definition_internal =
  `Stage
    { Data.Entity_t.owner = "ownr";
      entity_type = `Stage;
      key = "GenStage";
      version = 1;
      id = "ownr:Stage:GenStage:1";
      entity = { minimal_stage with anchors = List.map anchor_ref anchors; generator }
    }
;;

let quest_definition quest : Data.Entity_t.entity_definition_internal =
  `Quest
    { Data.Entity_t.owner = "ownr";
      entity_type = `Quest;
      key = "GenQuest";
      version = 1;
      id = "ownr:Quest:GenQuest:1";
      entity = quest
    }
;;

let prefabs =
  [ prefab_definition "CryptHollowNest" "crypt.hollow_nest" `Crypt;
    prefab_definition "CryptOssuaryShrine" "crypt.ossuary_shrine" `Crypt
  ]
;;

let errors definitions = Validate.generator_error_messages definitions

let mentions ~substring errors =
  List.exists (fun m -> Base.String.is_substring m ~substring) errors
;;

let sound_world =
  prefabs
  @ [ anchor_definition "Spawn" (Some (binding `PlayerSpawn 0));
      anchor_definition "Pack0" (Some (binding `PackSpawn 0));
      anchor_definition "Pack1" (Some (binding `PackSpawn 1));
      anchor_definition "Boss" (Some (binding `BossSpawn 0));
      stage_definition [ "Spawn"; "Pack0"; "Pack1"; "Boss" ] (Some crypt);
      quest_definition
        (quest_of
           [ spawn_node 1 (anchor_ref "Pack0");
             spawn_node 2 (anchor_ref "Pack1");
             spawn_node 3 (anchor_ref "Boss")
           ])
    ]
;;

let test_a_sound_generated_stage_has_no_errors () =
  check (list string) "no errors" [] (errors sound_world)
;;

let wide_character_world ?structure character_type =
  let wide_ref = reference `Character "WideSpawn" in
  let character_data : Data.Character_t.character =
    { minimal_character with character_type; structure; body_radius = Some 0.6 }
  in
  let wide_character : Data.Entity_t.entity_definition_internal =
    `Character
      { Data.Entity_t.owner = "ownr";
        entity_type = `Character;
        key = "WideSpawn";
        version = 1;
        id = wide_ref.id;
        entity = character_data
      }
  in
  let narrow_spec = { crypt with corridor_body_class = Some 0.5 } in
  let stage = [ anchor_definition "Spawn" (Some (binding `PlayerSpawn 0)) ] in
  let anchors, spawns =
    match character_type with
    | `Adventurer -> [ "Spawn" ], []
    | _ ->
      ( [ "Spawn"; "Pack0" ],
        [ anchor_definition "Pack0" (Some (binding `PackSpawn 0));
          quest_definition (quest_of [ spawn_node_with_character 1 (anchor_ref "Pack0") wide_ref ])
        ] )
  in
  prefabs @ (wide_character :: stage) @ spawns @ [ stage_definition anchors (Some narrow_spec) ]
;;

let test_stage_class_validation_names_a_spawn_too_wide_for_its_corridors () =
  let messages = errors (wide_character_world `Slime) in
  check
    bool
    "names the character and radius"
    true
    (mentions ~substring:"WideSpawn:1 (radius 0.6)" messages)
;;

let test_stage_class_validation_skips_structures () =
  List.iter
    (fun character_type ->
      check (list string) "anchored structure passes" []
        (errors (wide_character_world ~structure:true character_type));
      check bool "moving character of the same radius is refused" true
        (mentions ~substring:"WideSpawn:1 (radius 0.6)"
           (errors (wide_character_world ~structure:false character_type))))
    [ `Adventurer; `Slime ]
;;

let test_a_static_stage_is_not_checked () =
  check
    (list string)
    "no generator, no bindings needed"
    []
    (errors [ anchor_definition "Spawn" None; stage_definition [ "Spawn" ] None ])
;;

let test_every_anchor_of_a_generated_stage_needs_a_binding () =
  let world =
    prefabs
    @ [ anchor_definition "Spawn" None; stage_definition [ "Spawn" ] (Some crypt) ]
  in
  check
    bool
    "unbound anchor named"
    true
    (mentions ~substring:"anchor ownr:Anchor:Spawn:1 needs a binding" (errors world))
;;

let patrol_point ?(radius = None) ?(team = None) key binding : Data.Entity_t.entity_definition_internal =
  `Anchor
    { Data.Entity_t.owner = "ownr";
      entity_type = `Anchor;
      key;
      version = 1;
      id = (anchor_ref key).id;
      entity =
        `SpawnPoint
          { Data.Anchor_t.anchor_type = `SpawnPoint;
            metadata = minimal_metadata;
            transform = minimal_transform;
            binding = Some binding;
            team;
            radius
          }
    }
;;

let patrol_world ?(quest = []) spec patrols =
  let key_of_anchor (d : Data.Entity_t.entity_definition_internal) =
    match d with
    | `Anchor { key; _ } -> key
    | _ -> failwith "an anchor"
  in
  prefabs
  @ [ anchor_definition "Spawn" (Some (binding `PlayerSpawn 0)) ]
  @ patrols
  @ [ stage_definition ("Spawn" :: List.map key_of_anchor patrols) (Some spec) ]
  @ if quest = [] then [] else [ quest_definition (quest_of quest) ]
;;

(* the spawn of [node], changed by [f] *)
let with_spawn f (node : Data.Quest_t.quest_node_internal) : Data.Quest_t.quest_node_internal =
  match node with
  | `Action ({ action = `Spawn ({ spawn; _ } as a); _ } as n) -> `Action { n with action = `Spawn { a with spawn = f spawn } }
  | n -> n
;;

(* a patrol circuit is a loop of a maze's paths (fey-rs #541): a PatrolLoop binding on any other generator is refused *)
let test_a_patrol_loop_binds_only_on_a_maze () =
  let world spec = patrol_world spec [ patrol_point "Patrol" (binding `PatrolLoop 0) ] in
  let refused = "anchor ownr:Anchor:Patrol:1 is bound to the PatrolLoop slot" in
  check bool "refused on a crypt" true (mentions ~substring:refused (errors (world crypt)));
  check (list string) "a sound patrol on a maze" [] (errors (world maze_spec))
;;

(* the bound anchor is a monster spawn point with no radius, and the maze lays at most [patrol_circuits] circuits *)
let test_a_patrol_loop_binds_a_monster_point_within_the_cap () =
  let refused world substring = check bool substring true (mentions ~substring (errors world)) in
  refused
    (patrol_world maze_spec [ anchor_definition "Patrol" (Some (binding `PatrolLoop 0)) ])
    "is bound to the PatrolLoop slot, which only a monster SpawnPoint may be";
  refused
    (patrol_world maze_spec [ patrol_point ~team:(Some `Ally) "Patrol" (binding `PatrolLoop 0) ])
    "is bound to the PatrolLoop slot, which only a monster SpawnPoint may be";
  refused
    (patrol_world maze_spec [ patrol_point ~radius:(Some 1.) "Patrol" (binding `PatrolLoop 0) ])
    "patrol anchor ownr:Anchor:Patrol:1 has a radius";
  let points n = List.init n (fun i -> patrol_point (Printf.sprintf "Patrol%d" i) (binding `PatrolLoop i)) in
  check (list string) "two circuits" [] (errors (patrol_world maze_spec (points 2)));
  refused (patrol_world maze_spec (points 3)) "has ordinal 2, the maze lays at most 2 circuits";
  let every min_count : G.anchor_binding = { slot = `PatrolLoop; ordinal = None; every = Some true; min_count } in
  check (list string) "every, two at least" [] (errors (patrol_world maze_spec [ patrol_point "Patrol" (every (Some 2)) ]));
  refused (patrol_world maze_spec [ patrol_point "Patrol" (every (Some 3)) ]) "asks for 3 circuits, the maze lays at most 2"
;;

(* one monster spawns at a patrol point, once: no count above one, no tier adds or companions, no second spawn, no
   reinforcements or drains; an ordinary spawn point keeps its packs *)
let test_a_patrol_spawn_point_takes_one_monster_once () =
  let patrol = [ patrol_point "Patrol" (binding `PatrolLoop 0) ] in
  let at = anchor_ref "Patrol" in
  let quest_errors ?(more = []) quest = errors (patrol_world ~quest maze_spec (patrol @ more)) in
  check (list string) "one monster" [] (quest_errors [ spawn_node 1 at ]);
  let refused quest substring = check bool substring true (mentions ~substring (quest_errors quest)) in
  refused
    [ with_spawn (fun s -> { s with spawn_count = 2 }) (spawn_node 1 at) ]
    "spawns 2 at patrol anchor ownr:Anchor:Patrol:1, which takes one monster";
  refused [ with_spawn (fun s -> { s with tier_adds = Some true }) (spawn_node 1 at) ] "adds tier adds at patrol anchor";
  refused [ spawn_node 1 at; spawn_node 2 at ] "spawns 2 times at patrol anchor";
  let reinforcements : Data.Quest_t.quest_node_internal =
    match spawn_node 3 at with
    | `Action ({ action = `Spawn { spawn; _ }; _ } as n) ->
      `Action
        { n with
          action =
            `StartReinforcements { action_type = `StartReinforcements; spawn; interval = 30.; cap = 2; rewards = false }
        }
    | n -> n
  in
  refused [ reinforcements ] "starts reinforcements at patrol anchor";
  let pack =
    with_spawn (fun s -> { s with spawn_count = 3; tier_adds = Some true }) (spawn_node 1 (anchor_ref "Pack"))
  in
  check
    bool
    "a pack elsewhere"
    false
    (mentions
       ~substring:"patrol anchor"
       (quest_errors ~more:[ anchor_definition "Pack" (Some (binding `PackSpawn 0)) ] [ pack ]))
;;

let test_ordinals_must_be_contiguous () =
  let world =
    prefabs
    @ [ anchor_definition "Pack0" (Some (binding `PackSpawn 0));
        anchor_definition "Pack2" (Some (binding `PackSpawn 2));
        stage_definition [ "Pack0"; "Pack2" ] (Some crypt)
      ]
  in
  check
    bool
    "gap in the ordinals"
    true
    (mentions ~substring:"ordinals of the PackSpawn anchors are 0, 2" (errors world));
  let repeated =
    prefabs
    @ [ anchor_definition "A" (Some (binding `Shrine 0));
        anchor_definition "B" (Some (binding `Shrine 0));
        stage_definition [ "A"; "B" ] (Some crypt)
      ]
  in
  check
    bool
    "repeated ordinal"
    true
    (mentions ~substring:"ordinals of the Shrine anchors are 0, 0" (errors repeated))
;;

let every_binding slot ordinal : G.anchor_binding = { slot; ordinal; every = Some true; min_count = None }

let test_every_binds_a_template_lamp_post_or_spawn_point_only () =
  let stage anchor = prefabs @ [ anchor; stage_definition [ "Lamp" ] (Some crypt) ] in
  check
    (list string)
    "a lamp post may repeat"
    []
    (errors (stage (lamp_definition "Lamp" (Some (every_binding `Marker None)))));
  check
    (list string)
    "a healing shrine may repeat"
    []
    (errors (stage (shrine_definition "Lamp" (Some (every_binding `Healing None)))));
  check
    (list string)
    "a sacrifice shrine may repeat (#541)"
    []
    (errors (stage (sacrifice_definition "Lamp" (Some (every_binding `Sacrifice None)))));
  check
    bool
    "a portal may not"
    true
    (mentions
       ~substring:"bound with every, which only a LampPost, a HealingShrine, a SacrificeShrine, a SpawnPoint or a Lever may be"
       (errors (stage (anchor_definition "Lamp" (Some (every_binding `Marker None))))));
  check
    bool
    "no ordinal with every"
    true
    (mentions
       ~substring:"bound with every, so it has no ordinal"
       (errors (stage (lamp_definition "Lamp" (Some (every_binding `Marker (Some 1)))))))
;;

let key_of (d : Data.Entity_t.entity_definition_internal) =
  match d with
  | `Anchor { key; _ } -> key
  | _ -> failwith "an anchor"
;;

let test_a_gated_stage_needs_its_levers_and_its_gate_pack () =
  let gated = { crypt with gates = Some gates_of_crypt } in
  let stage anchors = prefabs @ anchors @ [ stage_definition (List.map key_of anchors) (Some gated) ] in
  let lever = lever_definition "Lever" (Some (every_binding `Lever None)) in
  let pack = anchor_definition "GatePack" (Some (binding `GatePack 0)) in
  check (list string) "a sound gated stage" [] (errors (stage [ lever; pack ]));
  check
    bool
    "no lever"
    true
    (mentions ~substring:"needs an anchor bound to the Lever slot" (errors (stage [ pack ])));
  check
    bool
    "no gate pack"
    true
    (mentions ~substring:"needs an anchor bound to the GatePack slot" (errors (stage [ lever ])));
  let single = lever_definition "Lever" (Some (binding `Lever 0)) in
  check
    bool
    "a lever per gate is a template"
    true
    (mentions ~substring:"must be bound with every" (errors (stage [ single; pack ])));
  let elsewhere = anchor_definition "Pack" (Some (binding `PackSpawn 0)) in
  let wrong = { gated with gates = Some { gates_of_crypt with locked = Some { wake = [ { Data.Spawn_t.spawn_count = 1; character; anchor = anchor_ref "Pack"; target_adventurer_on_spawn = false; tier_adds = None; assault = None } ] } } } in
  check
    bool
    "the wake spawn must stand on the gate pack"
    true
    (mentions
       ~substring:"not bound to the GatePack slot"
       (errors (prefabs @ [ lever; pack; elsewhere; stage_definition [ "Lever"; "GatePack"; "Pack" ] (Some wrong) ])))
;;

let test_a_nest_guard_needs_several_boss_rooms () =
  let guard n = anchor_definition (Printf.sprintf "Guard%d" n) (Some (binding `NestGuard n)) in
  let branch = requirement `Boss 1 1 `Huge ~path:`Branch ~placement:(placement ~min_depth:3 ()) in
  let nests = { crypt with requirements = crypt.requirements @ [ branch; branch ] } in
  let stage guards spec =
    errors (prefabs @ guards @ [ stage_definition (List.map key_of guards) (Some spec) ])
  in
  let refused = mentions ~substring:"is bound to NestGuard" in
  check (list string) "one before each of three nests" [] (stage [ guard 0; guard 1; guard 2 ] nests);
  check bool "no fourth" true (refused (stage [ guard 3 ] nests));
  check bool "one nest keeps the pack of its room" true (refused (stage [ guard 0 ] crypt))
;;

(* The Rust test of the same cases: mapgen/tests.rs nests_too_far_apart_for_the_map_are_refused_with_the_size_that_carries_them *)
let test_nests_too_far_apart_for_the_map_are_refused () =
  let side = requirement `Boss 1 1 `Huge ~path:`Branch ~placement:(placement ~min_depth:3 ()) in
  let spec nests_apart main_path =
    { crypt with
      requirements =
        replace_role
          `Boss
          (requirement `Boss 1 1 `Huge ~path:`MainPath ~placement:(placement ~farthest:true ~min_depth:4 ()))
          crypt.requirements
        @ [ side; side ];
      connections = { crypt.connections with main_path };
      nests_apart
    }
  in
  let problem spec = Mapgen_check.nests_apart_problem spec in
  check (option string) "not asked" None (problem (spec None (range 6 7)));
  check (option string) "carried" None (problem (spec (Some 4) (range 6 7)));
  check
    (option string)
    "too far apart"
    (Some
       "3 nests 5 rooms apart: a main path of 6 rooms with branches of at most 2 does not carry them, 8 would")
    (problem (spec (Some 5) (range 6 7)));
  check bool "a problem of the spec" true (has_problem ~substring:"nests 5 rooms apart" (spec (Some 5) (range 6 7)))
;;

let test_the_tour_of_the_bosses_has_a_range () =
  let par min max : G.par_rule =
    { boss_path = { min = 0.; max = 1. }; tour = Some { min; max } }
  in
  let problem min max = has_problem ~substring:"par tour" { crypt with par = Some (par min max) } in
  check bool "a range" false (problem 200. 300.);
  check bool "upside down" true (problem 300. 200.)
;;

let test_a_chest_and_its_guard_belong_together () =
  let chest = chest_definition "Chest" "Guards" (Some (binding `Chest 0)) in
  let guards = anchor_definition "Guards" (Some (binding `ChestGuard 0)) in
  let spawn_point key binding : Data.Entity_t.entity_definition_internal =
    `Anchor
      { Data.Entity_t.owner = "ownr";
        entity_type = `Anchor;
        key;
        version = 1;
        id = (anchor_ref key).id;
        entity =
          `SpawnPoint
            { Data.Anchor_t.anchor_type = `SpawnPoint;
              metadata = minimal_metadata;
              transform = minimal_transform;
              binding;
              team = None;
              radius = Some 3.
            }
      }
  in
  let guard_spawn = spawn_point "Guards" (Some (binding `ChestGuard 0)) in
  let chest_errors definitions = Validate.chest_error_messages definitions in
  let stage anchors = stage_definition anchors (Some crypt) in
  check
    (list string)
    "a sound chest"
    []
    (chest_errors [ chest; guard_spawn; stage [ "Chest"; "Guards" ] ]);
  check
    bool
    "the guard must be a SpawnPoint"
    true
    (mentions
       ~substring:"is not a SpawnPoint anchor"
       (chest_errors [ chest; guards; stage [ "Chest"; "Guards" ] ]));
  check
    bool
    "the guard must be on the chest's stage"
    true
    (mentions
       ~substring:"is not an anchor of the same stage"
       (chest_errors [ chest; guard_spawn; stage [ "Chest" ] ]));
  let misbound = spawn_point "Guards" (Some (binding `PackSpawn 0)) in
  check
    bool
    "on a generated stage the guard is bound to the ChestGuard slot"
    true
    (mentions
       ~substring:"to the ChestGuard slot"
       (chest_errors [ chest; misbound; stage [ "Chest"; "Guards" ] ]));
  let second = chest_definition "Second" "Guards" (Some (binding `Chest 1)) in
  check
    bool
    "a stage has one chest"
    true
    (mentions
       ~substring:"more than one chest"
       (chest_errors [ chest; second; guard_spawn; stage [ "Chest"; "Second"; "Guards" ] ]))
;;

let test_an_infeasible_spec_on_a_stage_is_a_build_error () =
  let deep =
    { crypt with
      requirements =
        replace_role
          `Boss
          (requirement
             `Boss
             1
             1
             `Huge
             ~path:`MainPath
             ~placement:(placement ~farthest:true ~min_depth:20 ()))
          crypt.requirements
    }
  in
  let world = prefabs @ [ stage_definition [] (Some deep) ] in
  check
    bool
    "stage named, rule named"
    true
    (mentions ~substring:"Stage ownr:Stage:GenStage:1 generator: boss must be at depth >= 20" (errors world))
;;

let test_a_missing_prefab_is_an_error () =
  let world = [ stage_definition [] (Some crypt) ] in
  check
    bool
    "unknown prefab"
    true
    (mentions ~substring:"unknown prefab CryptHollowNest" (errors world))
;;

let test_a_quest_the_spec_cannot_hold_is_refused () =
  (* a main path of exactly four rooms leaves two inner rooms; three shrines on it cannot fit *)
  let tight =
    { crypt with
      requirements =
        [ requirement `Entrance 1 1 `Medium;
          requirement
            `Boss
            1
            1
            `Huge
            ~path:`MainPath
            ~placement:(placement ~farthest:true ~min_depth:2 ());
          requirement `Rest 1 1 `Medium ~path:`MainPath;
          requirement `Combat 1 3 `Large
        ];
      connections = { crypt.connections with main_path = range 4 4 };
      pinned = None
    }
  in
  let shrines =
    [ anchor_definition "Shrine0" (Some (binding `Shrine 0));
      anchor_definition "Shrine1" (Some (binding `Shrine 1));
      anchor_definition "Shrine2" (Some (binding `Shrine 2));
      anchor_definition "Boss" (Some (binding `BossSpawn 0))
    ]
  in
  let quest names =
    quest_definition (quest_of (List.mapi (fun i n -> spawn_node (i + 1) (anchor_ref n)) names))
  in
  let world names =
    prefabs
    @ shrines
    @ [ stage_definition [ "Shrine0"; "Shrine1"; "Shrine2"; "Boss" ] (Some tight); quest names ]
  in
  check (list string) "one shrine fits" [] (errors (world [ "Shrine0"; "Boss" ]));
  let refused = errors (world [ "Shrine0"; "Shrine1"; "Shrine2"; "Boss" ]) in
  check
    bool
    "three shrines do not"
    true
    (mentions
       ~substring:"Quest ownr:Quest:GenQuest:1 cannot run on generated stage ownr:Stage:GenStage:1: the main path needs 3 required rooms"
       refused)
;;

let test_a_quest_anchor_without_a_binding_is_refused () =
  let world =
    prefabs
    @ [ anchor_definition "Boss" (Some (binding `BossSpawn 0));
        anchor_definition "Loose" None;
        stage_definition [ "Boss"; "Loose" ] (Some crypt);
        quest_definition (quest_of [ spawn_node 1 (anchor_ref "Loose") ])
      ]
  in
  check
    bool
    "quest anchor without binding"
    true
    (mentions ~substring:"names anchor ownr:Anchor:Loose:1, which has no binding" (errors world))
;;

let test_room_prefabs_are_checked () =
  let twin = prefabs @ [ prefab_definition "Twin" "crypt.hollow_nest" `Crypt ] in
  check
    bool
    "duplicate prefab_id"
    true
    (mentions ~substring:"prefab_id crypt.hollow_nest is used by another prefab" (errors twin));
  let outside : Data.Entity_t.entity_definition_internal =
    `RoomPrefab
      { Data.Entity_t.owner = "ownr";
        entity_type = `RoomPrefab;
        key = "Wide";
        version = 1;
        id = "ownr:RoomPrefab:Wide:1";
        entity =
          { minimal_room_prefab with
            slots = [ { slot = `Shrine; x = 30.; z = 0.; area = None } ]
          }
      }
  in
  check
    bool
    "slot outside the room"
    true
    (mentions ~substring:"slot at (30, 0) is outside the 18 x 18 room" (errors [ outside ]))
;;

let test_prefab_ids_have_a_dotted_lower_case_shape () =
  let valid id = Data.Validation.validate_prefab_id id in
  check bool "crypt.hollow_nest" true (valid "crypt.hollow_nest");
  check bool "upper case" false (valid "Crypt.Hollow");
  check bool "no theme" false (valid "hollow_nest");
  check bool "empty tail" false (valid "crypt.")
;;

let test_the_generator_spec_round_trips_through_json () =
  let json = Data.Generator_j.string_of_generator_spec crypt in
  check bool "round trip" true (Data.Generator_j.generator_spec_of_string json = crypt);
  check
    bool
    "optional fields are left out"
    false
    (Base.String.is_substring json ~substring:"\"gates\"")
;;

let () =
  run
    "Mapgen"
    [ ( "Spec feasibility",
        [ test_case "The shipped crypt has no problems" `Quick test_the_shipped_crypt_has_no_problems;
          test_case "An infeasible spec lists every problem" `Quick test_an_infeasible_spec_lists_every_problem;
          test_case "Prefabs must exist and match the generator" `Quick test_prefabs_must_exist_and_match_the_generator;
          test_case "Impossible pins are refused" `Quick test_impossible_pins_are_refused;
          test_case "Par must not be upside down" `Quick test_par_must_not_be_upside_down;
          test_case "A sewer is a crypt with a sluice and fords" `Quick test_a_sewer_is_a_crypt_with_a_sluice_and_fords;
          test_case "A maze is a crypt without sewer or gates" `Quick test_a_maze_is_a_crypt_without_sewer_or_gates;
          test_case
            "A maze holds only its entrance, centre and combat rooms"
            `Quick
            test_a_maze_holds_only_its_entrance_centre_and_combat_rooms;
          test_case "Only a forest or a swamp has water rules" `Quick test_only_a_forest_or_a_swamp_has_water_rules;
          test_case "Only a forest has wildlife rules" `Quick test_only_a_forest_has_wildlife_rules;
          test_case "Only a crypt places gates" `Quick test_only_a_crypt_places_gates;
          test_case "Only a forest places guard packs" `Quick test_only_a_forest_places_guard_packs;
          test_case "Slot rooms are checked" `Quick test_slot_rooms_are_checked;
          test_case "A guard on a room with its own pack is refused" `Quick test_a_guard_on_a_room_with_its_own_pack_is_refused;
          test_case "Slot rooms name a role whose every room holds the slot" `Quick
            test_slot_rooms_name_a_role_whose_every_room_holds_the_slot
        ] );
      ( "Quest demands",
        [ test_case "Demands count slots by ordinal" `Quick test_demands_count_slots_by_ordinal;
          test_case "Unbound anchors are reported" `Quick test_unbound_anchors_are_reported;
          test_case "LitAtLeast anchors are reported when unbound" `Quick test_lit_at_least_anchors_are_reported_when_unbound;
          test_case "Demands raise the requirements" `Quick test_demands_raise_the_requirements;
          test_case "A prefab chest demand counts its role only" `Quick test_a_prefab_chest_demand_counts_its_role_only;
          test_case "A guarded room holds a pack" `Quick test_a_guarded_room_holds_a_pack;
          test_case "A trail demand asks for no room" `Quick test_a_trail_demand_asks_for_no_room;
          test_case "Water and cocoon demands ask for no room" `Quick test_water_and_cocoon_demands_ask_for_no_room;
          test_case "A chest guard demand asks for a treasure room" `Quick test_a_chest_guard_demand_asks_for_a_treasure_room;
          test_case "The maze quest asks for no treasure room" `Quick test_the_maze_quest_asks_for_no_treasure_room;
          test_case "A swamp shrine asks for no rest room" `Quick test_a_swamp_shrine_asks_for_no_rest_room;
          test_case "Lever and gate pack demands ask for no room" `Quick test_lever_and_gate_pack_demands_ask_for_no_room
        ] );
      ( "Dataset rules",
        [ test_case "A sound generated stage has no errors" `Quick test_a_sound_generated_stage_has_no_errors;
          test_case "The corridor class names an oversized quest spawn" `Quick test_stage_class_validation_names_a_spawn_too_wide_for_its_corridors;
          test_case "The corridor class skips structures" `Quick test_stage_class_validation_skips_structures;
          test_case "A static stage is not checked" `Quick test_a_static_stage_is_not_checked;
          test_case "Every anchor needs a binding" `Quick test_every_anchor_of_a_generated_stage_needs_a_binding;
          test_case "A patrol loop binds only on a maze" `Quick test_a_patrol_loop_binds_only_on_a_maze;
          test_case "A patrol loop binds a monster point within the cap" `Quick
            test_a_patrol_loop_binds_a_monster_point_within_the_cap;
          test_case "A patrol spawn point takes one monster once" `Quick test_a_patrol_spawn_point_takes_one_monster_once;
          test_case "Ordinals must be contiguous" `Quick test_ordinals_must_be_contiguous;
          test_case "Every binds a template lamp post only" `Quick test_every_binds_a_template_lamp_post_or_spawn_point_only;
          test_case "A gated stage needs its levers and gate pack" `Quick test_a_gated_stage_needs_its_levers_and_its_gate_pack;
          test_case "A nest guard needs several boss rooms" `Quick test_a_nest_guard_needs_several_boss_rooms;
          test_case "Nests too far apart for the map are refused" `Quick test_nests_too_far_apart_for_the_map_are_refused;
          test_case "The tour of the bosses has a range" `Quick test_the_tour_of_the_bosses_has_a_range;
          test_case "A chest and its guard belong together" `Quick test_a_chest_and_its_guard_belong_together;
          test_case "An infeasible spec is a build error" `Quick test_an_infeasible_spec_on_a_stage_is_a_build_error;
          test_case "A missing prefab is an error" `Quick test_a_missing_prefab_is_an_error;
          test_case "A quest the spec cannot hold is refused" `Quick test_a_quest_the_spec_cannot_hold_is_refused;
          test_case "A quest anchor without a binding is refused" `Quick test_a_quest_anchor_without_a_binding_is_refused;
          test_case "Room prefabs are checked" `Quick test_room_prefabs_are_checked;
          test_case "Prefab ids have a dotted lower case shape" `Quick test_prefab_ids_have_a_dotted_lower_case_shape;
          test_case "The generator spec round trips through JSON" `Quick test_the_generator_spec_round_trips_through_json
        ] )
    ]
;;
