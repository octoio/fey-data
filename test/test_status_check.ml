(* One status per meaning (fey-rs #427): a status is not titled after a stat, and is applied one way only,
   with a picture family that agrees. *)
open Alcotest
open Test_fixtures

let stat key stat_type title ~lower_is_better : Data.Entity_t.entity_definition_internal =
  `Stat
    { Data.Entity_t.owner = "ownr";
      entity_type = `Stat;
      key;
      version = 1;
      id = "ownr:Stat:" ^ key ^ ":1";
      entity =
        { minimal_stat with
          stat_type;
          metadata = { minimal_metadata with title };
          display = { minimal_stat.display with lower_is_better }
        }
    }
;;

let status key title ?vfx stat : Data.Entity_t.entity_definition_internal =
  `Status
    { Data.Entity_t.owner = "ownr";
      entity_type = `Status;
      key;
      version = 1;
      id = "ownr:Status:" ^ key ^ ":1";
      entity =
        { minimal_status with
          metadata = { minimal_metadata with title };
          mechanic = `StatChange { Data.Status_t.mechanic_type = `StatChange; stat };
          kind = Option.map (fun _ -> `Physical) vfx;
          vfx = Option.map (fun effect -> { Data.Vfx_t.effect; replaces_borrowed_ring = None; body = None; struck = None; ended = None }) vfx
        }
    }
;;

let effect status_key base : Data.Effect_t.status_effect =
  { Data.Effect_t.target_mechanic = `Self { mechanic_type = `Self };
    target = `Ally;
    durations = [];
    scalers = [ { base; scaling = { min = 0.; max = 0. }; stat = `AttackPower } ];
    status =
      { minimal_entity_reference with
        entity_type = `Status;
        key = status_key;
        id = "ownr:Status:" ^ status_key ^ ":1"
      };
    dispel = None;
    drain = None;
    pulsed = None
  }
;;

let skill_with skill_key ?triggers child : Data.Entity_t.entity_definition_internal =
  `Skill
    { Data.Entity_t.owner = "ownr";
      entity_type = `Skill;
      key = skill_key;
      version = 1;
      id = "ownr:Skill:" ^ skill_key ^ ":1";
      entity =
        { minimal_skill with
          execution_root = { minimal_skill.execution_root with child };
          triggers
        }
    }
;;

(* A skill that puts [status_key] on its caster with a scaler of the given base *)
let applying skill_key status_key base =
  skill_with
    skill_key
    (`Status
      { Data.Skill_t.skill_action_node_type = `Status; presentation_roles = None; zone = None;
        name = "apply";
        status_effect = effect status_key base;
        along = None
      })
;;

let damage_taken = stat "DamageTakenModifier" `DamageTakenModifier "Damage Taken Modifier" ~lower_is_better:true
let movement = stat "MovementSpeed" `MovementSpeed "Movement Speed" ~lower_is_better:false
let files definitions =
  List.map
    (fun definition ->
      ( Data.Common_j.string_of_entity_reference
          (Gamedata.Dataset.entity_reference_of_entity_definition definition),
        definition ))
    definitions
;;

let count definitions = List.length (Gamedata.Status_check.error_messages (files definitions))
let titles definitions = List.length (Gamedata.Status_check.title_error_messages definitions)

let test_a_status_is_not_titled_after_a_stat () =
  check int "the stat's title" 1 (titles [ movement; status "Swift" "Movement Speed" `MovementSpeed ]);
  check int "the stat's key without its modifier" 1
    (titles [ damage_taken; status "Guard" "Damage Taken" `DamageTakenModifier ]);
  check int "the stat's key as a title" 1
    (titles [ damage_taken; status "Guard" "DamageTakenModifier" `DamageTakenModifier ]);
  let labelled : Data.Entity_t.entity_definition_internal =
    match damage_taken with
    | `Stat ({ entity; _ } as d) ->
      `Stat { d with entity = { entity with display = { entity.display with label = Some "Damage taken" } } }
    | other -> other
  in
  check int "the stat's display label" 1
    (titles [ labelled; status "Guard" "Damage Taken" `DamageTakenModifier ]);
  check int "another name" 0 (titles [ movement; damage_taken; status "Swift" "Swift" `MovementSpeed ])
;;

let test_a_mechanism_named_after_a_stat_is_caught () =
  let regen = stat "HealthRegen" `HealthRegen "Health Regeneration" ~lower_is_better:false in
  check int "Health Regen is the stat HealthRegen" 1 (titles [ regen; status "Regen" "Health Regen" `HealthRegen ])
;;

let test_a_status_applied_as_gain_and_loss_is_two_meanings () =
  let guard = status "Guard" "Guard" `DamageTakenModifier in
  check int "one way" 0 (count [ damage_taken; guard; applying "A" "Guard" (-0.3); applying "B" "Guard" (-0.6) ]);
  check int "both ways" 1 (count [ damage_taken; guard; applying "A" "Guard" (-0.3); applying "B" "Guard" 0.3 ])
;;

let test_the_picture_agrees_with_the_direction () =
  let guard vfx = status "Guard" "Guard" ~vfx `DamageTakenModifier in
  check int "less damage taken with a buff" 0
    (count [ damage_taken; guard "buff/ward"; applying "A" "Guard" (-0.3) ]);
  check int "less damage taken with a debuff" 1
    (count [ damage_taken; guard "debuff/vulnerable"; applying "A" "Guard" (-0.3) ]);
  check int "more damage taken with a buff" 1
    (count [ damage_taken; guard "buff/ward"; applying "A" "Guard" 0.3 ]);
  let swift vfx = status "Swift" "Swift" ~vfx `MovementSpeed in
  check int "a speed gain with a buff" 0 (count [ movement; swift "buff/haste"; applying "A" "Swift" 0.5 ]);
  check int "a speed gain with a debuff" 1 (count [ movement; swift "debuff/slow"; applying "A" "Swift" 0.5 ]);
  check int "a control picture says nothing" 0
    (count [ movement; swift "control/swap"; applying "A" "Swift" 0.5 ])
;;

let pinned definition expected =
  check
    (list (pair string int))
    "the applications found"
    expected
    (Gamedata.Status_check.all_applications [ definition ])
;;

(* Each carrier of a status application is pinned: a schema change that renames one must break here, not
   leave the rule blind *)
let applying_trigger application =
  let trigger =
    { Data.Trigger_t.key = "t"; text = None;
      on = `Hit;
      relation = None; centre = None;
      chance = 1.;
      cooldown = 0.;
      min_amount = None; min_amount_share = None;
      status = None;
      min_stacks = None; first_attack = None; below_share = None; in_turn = None; random_summon = None; own_basic_attack = None; once_per_blow = None; min_enemies = None; per_charge = None; inflicts = None; max_range = None;
      kind = None; max_chain = None; skip_ticks = None; every = None; skip_bosses = None; skip_summons = None; hurt_by_owner = None; by_applier = None; repeats = None;
      label_skill = None; terminal = None;
      effects = [ { Data.Trigger_t.hit = None; status = Some application; skill = None; exclude_other = None; summon = None; echo = None; spread = None; imbue = None; imbued = None; whole = None; collapse = None; per_stack = None; gold = None; most_hurt = None; stacks = None; repeat_trap = None; heal_share = None; shorten_cooldowns = None; card_combo = None } ]
    }
  in
  trigger
;;

let test_shared_heal () =
  let errors ?(duration = Some 3.) ?(tick_rate = 1.) hit =
    let healing =
      match status "Care" "Care" `AttackPower with
      | `Status ({ entity; _ } as d) ->
        let mechanic = `HitOverTime { Data.Status_t.mechanic_type = `HitOverTime; hit; tick_rate } in
        let stack = { entity.stack with scaling_strategy = `Additive } in
        `Status { d with entity = { entity with mechanic; duration; stack } }
      | other -> other
    in
    let trigger = applying_trigger { (effect "Care" 1.) with scalers = []; durations = [] } in
    let effects = List.map (fun (e : Data.Trigger_t.trigger_effect) -> { e with heal_share = Some 0.3 }) trigger.effects in
    let trigger = { trigger with effects; on = `Heal; terminal = Some true } in
    let skill = skill_with "S" ~triggers:[ trigger ] minimal_skill.execution_root.child in
    List.length (Gamedata.Status_check.shared_heal_errors (files [ skill; healing ]))
  in
  check int "split the copy among healing ticks" 0 (errors `Heal);
  check int "no damage" 1 (errors `Damage);
  check int "no duration" 1 (errors ~duration:None `Heal);
  check int "at least one tick" 1 (errors ~tick_rate:4. `Heal)
;;

let test_passive_strength () =
  let wound =
    match status "Wound" "Wound" `AttackPower with
    | `Status ({ entity; _ } as d) ->
      let mechanic = `HitOverTime { Data.Status_t.mechanic_type = `HitOverTime; hit = `Damage; tick_rate = 1. } in
      let passive_strength = Some { Data.Status_t.base = 1.; power = 0.02 } in
      `Status { d with entity = { entity with mechanic; duration = Some 3.; passive_strength } }
    | other -> other
  in
  let errors ?stacks application =
    let trigger = applying_trigger application in
    let effects = List.map (fun (e : Data.Trigger_t.trigger_effect) -> { e with stacks }) trigger.effects in
    let trigger = { trigger with effects } in
    let weapon =
      match minimal_weapon_entity_definition with
      | `Weapon ({ entity; _ } as d) -> `Weapon { d with entity = { entity with triggers = Some [ trigger ] } }
      | other -> other
    in
    let skill = skill_with "S" ~triggers:[ trigger ] minimal_skill.execution_root.child in
    List.length (Gamedata.Status_check.passive_strength_error_messages (files [ weapon; skill; wound ]))
  in
  let application = effect "Wound" 1. in
  check int "only the weapon overrides a standard wound" 1 (errors application);
  check int "the weapon uses its standard strength" 0 (errors { application with scalers = [] });
  check int "too many at once" 1
    (errors ~stacks:(minimal_status.stack.size + 1) { application with scalers = [] });
  check int "another status has its own strength" 0 (errors (effect "Other" 1.))
;;

let test_every_carrier_of_an_application_is_found () =
  let swift = "ownr:Status:Swift:1" in
  pinned (applying "S" "Swift" 0.5) [ swift, 1 ];
  let trigger = applying_trigger (effect "Swift" (-0.5)) in
  pinned (skill_with "T" ~triggers:[ trigger ] minimal_skill.execution_root.child) [ swift, -1 ];
  let projectile : Data.Entity_t.entity_definition_internal =
    `Projectile
      { Data.Entity_t.owner = "ownr";
        entity_type = `Projectile;
        key = "P";
        version = 1;
        id = "ownr:Projectile:P:1";
        entity =
          `Homing
            { minimal_projectile_homing with
              on_impact =
                [ `Status { Data.Projectile_t.impact_type = `Status; status_effect = effect "Swift" 0.5 } ]
            }
      }
  in
  pinned projectile [ swift, 1 ];
  let enraged : Data.Entity_t.entity_definition_internal =
    `Character
      { Data.Entity_t.owner = "ownr";
        entity_type = `Character;
        key = "C";
        version = 1;
        id = "ownr:Character:C:1";
        entity =
          { minimal_character with
            enrage = Some { Data.Character_t.after = 5.; effects = [ effect "Swift" 0.35 ]; closing_in = None }
          }
      }
  in
  pinned enraged [ swift, 1 ]
;;

(* fey-rs #902: the factor on damage dealt is the status's own, and its picture agrees with it *)
let test_a_factor_on_damage_dealt () =
  let held ?(vfx = "debuff/vulnerable") factor : Data.Entity_t.entity_definition_internal =
    match status "Held" "Held" ~vfx `MovementSpeed with
    | `Status ({ entity; _ } as d) ->
      `Status { d with entity = { entity with mechanic = `DamageDealt { mechanic_type = `DamageDealt; factor } } }
    | other -> other
  in
  let swift = [ movement; status "Swift" "Swift" `MovementSpeed; applying "A" "Swift" 0.5 ] in
  let bare : Data.Entity_t.entity_definition_internal =
    match applying "B" "Held" 1. with
    | `Skill ({ entity; _ } as d) ->
      let child =
        match entity.execution_root.child with
        | `Status node -> `Status { node with status_effect = { node.status_effect with scalers = [] } }
        | other -> other
      in
      `Skill { d with entity = { entity with execution_root = { entity.execution_root with child } } }
    | other -> other
  in
  check int "less, in a debuff's picture" 0 (count (held 0.8 :: bare :: swift));
  check int "with a strength of the application" 1 (count (held 0.8 :: applying "B" "Held" (-0.2) :: swift));
  check int "less, in a buff's picture" 1 (count (held ~vfx:"buff/haste" 0.8 :: bare :: swift));
  check int "more, in a debuff's picture" 1 (count (held 1.2 :: bare :: swift));
  List.iter
    (fun (factor, ok) -> check bool (string_of_float factor) ok (Data.Validation.damage_factor factor))
    [ 0.8, true; 1.5, true; 1., false; 0., false; -0.2, false; Float.nan, false ]
;;

(* fey-rs #902: only a called body hears its summoner and keeps a skill for casters *)
let test_only_a_called_body_hears_its_summoner () =
  let count definitions = List.length (Gamedata.Called_check.error_messages definitions) in
  let reference entity_type key : Data.Common_t.entity_reference =
    let name = match entity_type with `Skill -> "Skill" | _ -> "Character" in
    { owner = "ownr"; entity_type; key; version = 1; id = "ownr:" ^ name ^ ":" ^ key ^ ":1" }
  in
  let trigger effects : Data.Trigger_t.trigger =
    { key = "echo"; text = None; on = `SummonerCastFinish; kind = None; relation = None; centre = None;
      chance = 1.; cooldown = 0.; min_amount = None; min_amount_share = None; status = None;
      min_stacks = None; max_chain = None; skip_ticks = None; every = None; skip_bosses = None;
      skip_summons = None; inflicts = None; first_attack = None; own_basic_attack = None; once_per_blow = None; hurt_by_owner = None; by_applier = None; repeats = None; max_range = None; label_skill = None; terminal = None; below_share = None; in_turn = None; random_summon = None;
      min_enemies = None; per_charge = None; effects }
  in
  let nothing : Data.Trigger_t.trigger_effect =
    { hit = None; status = None; skill = None; exclude_other = None; summon = None; echo = None;
      spread = None; imbue = None; imbued = None; whole = None; card_combo = None; repeat_trap = None;
      collapse = None; gold = None; most_hurt = None; stacks = None; per_stack = None;
      heal_share = None; shorten_cooldowns = None }
  in
  let hears = trigger [] in
  let skill ?(triggers = []) ?summons key : Data.Entity_t.entity_definition_internal =
    match applying key "Swift" 0.5 with
    | `Skill ({ entity; _ } as d) ->
      let effects : Data.Trigger_t.trigger list =
        match summons with
        | None -> triggers
        | Some character ->
          [ { (trigger []) with
              on = `Kill;
              effects =
                [ { nothing with
                    summon =
                      Some
                        { character = reference `Character character; lifetime = 1.; health_share = 1.;
                          damage_share = 0.; max_alive = 1; seek = None } } ] } ]
      in
      `Skill { d with id = "ownr:Skill:" ^ key ^ ":1"; entity = { entity with triggers = Some effects } }
    | other -> other
  in
  let body ?at_casters key skills : Data.Entity_t.entity_definition_internal =
    match minimal_character_entity_definition with
    | `Character c ->
      `Character
        { c with key; id = "ownr:Character:" ^ key ^ ":1";
          entity = { c.entity with skills = List.map (reference `Skill) skills; at_casters } }
    | other -> other
  in
  let echo = skill ~triggers:[ hears ] "Echo" in
  let call = skill ~summons:"Imp" "Call" in
  let kept = reference `Skill "Echo" in
  check int "a called body" 0 (count [ call; echo; body ~at_casters:kept "Imp" [ "Echo" ] ]);
  check int "the skill of a body nobody calls" 1 (count [ call; echo; body "Wolf" [ "Echo" ] ]);
  check int "a skill for casters on a body nobody calls" 1 (count [ call; body ~at_casters:kept "Wolf" [ "Echo" ] ]);
  let ring : Data.Entity_t.entity_definition_internal =
    match minimal_equipment_entity_definition with
    | `Equipment e -> `Equipment { e with entity = { e.entity with triggers = Some [ hears ] } }
    | other -> other
  in
  check int "an item" 1 (count [ call; body "Imp" []; ring ])
;;

let test_a_walk_that_finds_nothing_fails () =
  check int "stat changes and no application" 1 (count [ movement; status "Swift" "Swift" `MovementSpeed ]);
  check int "an application found" 0
    (count [ movement; status "Swift" "Swift" `MovementSpeed; applying "A" "Swift" 0.5 ])
;;

let contains part text =
  let n = String.length part in
  let rec at i = i + n <= String.length text && (String.sub text i n = part || at (i + 1)) in
  at 0
;;

(* #559: a status that owns its duration rejects an application carrying a Chrono duration as well *)
let test_a_doubled_duration_is_rejected () =
  let bleed : Data.Entity_t.entity_definition_internal =
    match status "Bleed" "Bleed" `MovementSpeed with
    | `Status ({ entity; _ } as d) -> `Status { d with entity = { entity with duration = Some 7.5 } }
    | other -> other
  in
  let lasting seconds : Data.Entity_t.entity_definition_internal =
    match applying "Rend" "Bleed" 0.5 with
    | `Skill ({ entity; _ } as d) ->
      let child =
        match entity.execution_root.child with
        | `Status node ->
          `Status
            { node with
              status_effect =
                { node.status_effect with durations = [ { duration = `Chrono; value = seconds } ] }
            }
        | other -> other
      in
      `Skill { d with entity = { entity with execution_root = { entity.execution_root with child } } }
    | other -> other
  in
  let owned definitions = Gamedata.Status_check.owned_duration_error_messages (files definitions) in
  check int "the status's duration only" 0 (List.length (owned [ bleed; applying "Rend" "Bleed" 0.5 ]));
  (match owned [ bleed; lasting 8. ] with
   | [ message ] ->
     check bool "names the file" true (contains "Rend" message);
     check bool "names the status" true (contains "status Bleed" message)
   | other -> fail (Printf.sprintf "%d errors for a doubled duration" (List.length other)));
  let plain = status "Bleed" "Bleed" `MovementSpeed in
  check int "a status without its own duration keeps the application's" 0
    (List.length (owned [ plain; lasting 8. ]))
;;

(* #559: a control status lives by its application's durations, so it cannot own one *)
let test_a_control_status_owns_no_duration () =
  let owning mechanic : Data.Entity_t.entity_definition_internal =
    match status "Stun" "Stun" `MovementSpeed with
    | `Status ({ entity; _ } as d) -> `Status { d with entity = { entity with mechanic; duration = Some 2. } }
    | other -> other
  in
  let errors definitions = Gamedata.Status_check.control_duration_error_messages definitions in
  (match errors [ owning (`CrowdControl { mechanic_type = `CrowdControl; effect = `Stun }) ] with
   | [ message ] -> check bool "names the status" true (contains "Status Stun" message)
   | other -> fail (Printf.sprintf "%d errors for a crowd control status with a duration" (List.length other)));
  check int "a Control status too" 1
    (List.length (errors [ owning (`Control { mechanic_type = `Control; mode = `Shuffle; possess_hostile = None; swap_guard = None; windup_secs = None }) ]));
  check int "a StatChange status may own one" 0
    (List.length (errors [ owning (`StatChange { mechanic_type = `StatChange; stat = `MovementSpeed }) ]))
;;

(* fey-rs#803: a drain heals by what the ticks take, so only a status that ticks damage can carry one *)
let test_only_a_damage_tick_can_be_drained () =
  let mechanic_of key mechanic =
    match status key key `MovementSpeed with
    | `Status ({ entity; _ } as d) -> `Status { d with entity = { entity with mechanic; kind = Some `Physical } }
    | other -> other
  in
  let ticking hit = `HitOverTime { Data.Status_t.mechanic_type = `HitOverTime; hit; tick_rate = 1. } in
  let patch : Data.Status_t.patch =
    { when_ = `Death;
      radius = 1.;
      delay = None;
      every = None;
      seconds = None;
      effects =
        [ { hit = None;
            status = Some { (effect "Wound" 1.) with drain = Some 1. };
            skill = None;
            exclude_other = None; summon = None; echo = None; spread = None; imbue = None; imbued = None; whole = None; collapse = None; per_stack = None; gold = None; most_hurt = None; stacks = None; repeat_trap = None; heal_share = None; shorten_cooldowns = None;
            card_combo = None
          }
        ];
      vfx = "fire/zone"; shelter = None }
  in
  let leaver =
    match status "Leaver" "Leaver" `MovementSpeed with
    | `Status ({ entity; _ } as d) -> `Status { d with entity = { entity with patches = Some [ patch ] } }
    | other -> other
  in
  let errors mechanic =
    Gamedata.Status_check.drain_error_messages (files [ mechanic_of "Wound" mechanic; leaver ])
  in
  check (list string) "what a patch applies is a reference of its status" [ "Wound" ]
    (List.map
       (fun (r : Data.Common_t.entity_reference) -> r.key)
       (Gamedata.Dataset.extract_entity_reference_from_entity_definition leaver));
  check int "a damage over time" 0 (List.length (errors (ticking `Damage)));
  check int "a heal over time" 1 (List.length (errors (ticking `Heal)));
  match errors (`StatChange { mechanic_type = `StatChange; stat = `MovementSpeed }) with
  | [ message ] ->
    check bool "names the file" true (contains "Leaver" message);
    check bool "names the status" true (contains "status Wound" message)
  | other -> fail (Printf.sprintf "%d errors for a drain on a stat change" (List.length other))
;;

(* fey-rs#967: a mark says which element a cast left on its owner *)
let test_a_mark_is_one_element_that_stays () =
  let mark ?duration ?(decay = false) key kind =
    match status key key `AttackPower with
    | `Status ({ entity; _ } as d) ->
      let stack = { entity.stack with decay = Some decay } in
      `Status { d with entity = { entity with kind; duration; stack } }
    | other -> other
  in
  let imbues marks =
    let trigger : Data.Trigger_t.trigger =
      { key = "leaves-it"; text = None; on = `CastFinish; kind = None; relation = None; centre = None; chance = 1.; cooldown = 0.;
        min_amount = None; min_amount_share = None; status = None; min_stacks = None; first_attack = None; below_share = None; in_turn = None; random_summon = None; own_basic_attack = None; once_per_blow = None; min_enemies = None; per_charge = None; inflicts = None; max_chain = None; skip_ticks = None;
        every = None; skip_bosses = None; skip_summons = None; hurt_by_owner = None; by_applier = None; repeats = None; max_range = None; label_skill = None; terminal = Some true;
        effects =
          [ { hit = None; status = None; skill = None; exclude_other = None; summon = None; echo = None; spread = None; imbued = None; whole = None; collapse = None; per_stack = None; gold = None; most_hurt = None; stacks = None; repeat_trap = None; heal_share = None; shorten_cooldowns = None;
              imbue = Some { marks = List.map Gamedata.Dataset.entity_reference_of_entity_definition marks };
              card_combo = None } ] }
    in
    let owner =
      match status "Blade" "Blade" `AttackPower with
      | `Status ({ entity; _ } as d) -> `Status { d with entity = { entity with triggers = Some [ trigger ] } }
      | other -> other
    in
    check int "every mark is a reference of its owner" (List.length marks)
      (List.length (Gamedata.Dataset.extract_entity_reference_from_entity_definition owner));
    List.length (Gamedata.Status_check.imbue_error_messages (files (owner :: marks)))
  in
  let fire = mark "FireMark" (Some `Fire) in
  check int "two elements" 0 (imbues [ fire; mark "FrostMark" (Some `Frost) ]);
  check int "one element twice" 2 (imbues [ fire; mark "EmberMark" (Some `Fire) ]);
  check int "no element" 1 (imbues [ mark "Blank" None ]);
  check int "Physical is none" 1 (imbues [ mark "Iron" (Some `Physical) ]);
  check int "it runs out" 1 (imbues [ mark ~duration:5. "Brief" (Some `Fire) ]);
  check int "it fades" 1 (imbues [ mark ~decay:true "Fading" (Some `Fire) ])
;;

(* fey-rs#948: what a collapse deals is what the ticks of the stacks had left, so that must be known *)
let test_a_collapse_takes_a_wound_with_a_time_of_its_own () =
  let ticking hit : Data.Status_t.status_effect_mechanic_internal =
    `HitOverTime { mechanic_type = `HitOverTime; hit; tick_rate = 1. }
  in
  let errors ?(duration = Some 7.5) ?(decay = false) mechanic =
    let wound =
      match status "Wound" "Wound" `AttackPower with
      | `Status ({ entity; _ } as d) ->
        `Status { d with entity = { entity with mechanic; duration; stack = { entity.stack with decay = Some decay } } }
      | other -> other
    in
    let trigger : Data.Trigger_t.trigger =
      { key = "tears"; text = None; on = `Hit; kind = None; relation = None; centre = None; chance = 1.; cooldown = 0.;
        min_amount = None; min_amount_share = None; status = None; min_stacks = None; first_attack = None; below_share = None; in_turn = None; random_summon = None; own_basic_attack = None; once_per_blow = None; min_enemies = None; per_charge = None; inflicts = None; max_chain = None; skip_ticks = None;
        every = None; skip_bosses = None; skip_summons = None; hurt_by_owner = None; by_applier = None; repeats = None; max_range = None; label_skill = None; terminal = None;
        effects =
          [ { hit = None; status = None; skill = None; exclude_other = None; summon = None; echo = None; spread = None; imbue = None;
              imbued = None; whole = None; per_stack = None; gold = None; most_hurt = None; stacks = None; repeat_trap = None; heal_share = None; shorten_cooldowns = None; card_combo = None;
              collapse = Some { factor = Some 1.5; status = Gamedata.Dataset.entity_reference_of_entity_definition wound } } ] }
    in
    let owner =
      match status "Claw" "Claw" `AttackPower with
      | `Status ({ entity; _ } as d) -> `Status { d with entity = { entity with triggers = Some [ trigger ] } }
      | other -> other
    in
    check int "the wound is a reference of its owner" 1
      (List.length (Gamedata.Dataset.extract_entity_reference_from_entity_definition owner));
    List.length (Gamedata.Status_check.collapse_error_messages (files [ owner; wound ]))
  in
  check int "a wound with its own time" 0 (errors (ticking `Damage));
  check int "no time of its own" 1 (errors ~duration:None (ticking `Damage));
  check int "it fades" 1 (errors ~decay:true (ticking `Damage));
  check int "it heals" 1 (errors (ticking `Heal));
  check int "it ticks nothing" 1 (errors (`StatChange { mechanic_type = `StatChange; stat = `MovementSpeed }))
;;

let test_only_swap_with_source_accepts_a_guard () =
  let swap_guard = Some { Data.Status_t.effects = [ effect "Ward" 1. ]; recall_fraction = 0.2 } in
  let accepts mode =
    let windup_secs = if mode = `Shuffle then None else Some 2.0 in
    let mechanic =
      `Control { Data.Status_t.mechanic_type = `Control; mode; possess_hostile = None; swap_guard; windup_secs }
    in
    Data.Validation.validate_status { minimal_status with mechanic }
  in
  check bool "swap" true (accepts `SwapWithSource);
  check bool "shuffle" false (accepts `Shuffle);
  check bool "dominate" false (accepts `Dominate)
;;

(* H209 (fey-rs #565): a takeover's wind-up is its status's: Dominate and SwapWithSource name a positive one,
   Shuffle none *)
let test_a_takeover_names_its_windup () =
  let valid mode windup_secs =
    let mechanic =
      `Control
        { Data.Status_t.mechanic_type = `Control; mode; possess_hostile = None; swap_guard = None; windup_secs }
    in
    Data.Validation.validate_status { minimal_status with mechanic }
  in
  check bool "dominate with 2 s" true (valid `Dominate (Some 2.0));
  check bool "swap with 2 s" true (valid `SwapWithSource (Some 2.0));
  check bool "dominate without" false (valid `Dominate None);
  check bool "swap of 0 s" false (valid `SwapWithSource (Some 0.0));
  check bool "shuffle without" true (valid `Shuffle None);
  check bool "shuffle with" false (valid `Shuffle (Some 2.0))
;;

let test_release_status () =
  let control mode =
    let windup_secs = if mode = `Shuffle then None else Some 2.0 in
    `Control { Data.Status_t.mechanic_type = `Control; mode; possess_hostile = None; swap_guard = None; windup_secs }
  in
  let check_target key mechanic expected =
    let target =
      match status key key `MovementSpeed with
      | `Status d -> `Status { d with entity = { d.entity with mechanic } }
      | _ -> assert false
    in
    let releases_status = Some (Gamedata.Dataset.entity_reference_of_entity_definition target) in
    let skill =
      match minimal_skill_entity_definition with
      | `Skill d -> `Skill { d with entity = { d.entity with releases_status } }
      | _ -> assert false
    in
    let errors = Gamedata.Status_check.error_messages (files [ skill; target ]) in
    check bool key expected
      (List.exists (fun msg -> contains "releases_status" msg && contains key msg) errors)
  in
  check_target "Dominated" (control `Dominate) false;
  check_target "SoulShuffle" (control `Shuffle) true;
  check_target "Bleed" (`StatChange { mechanic_type = `StatChange; stat = `MovementSpeed }) true
;;

let () =
  run
    "status_check"
    [ ( "status_check",
        [ test_case "Release requires Dominate" `Quick test_release_status;
          test_case "Only SwapWithSource accepts a guard" `Quick test_only_swap_with_source_accepts_a_guard;
          test_case "A takeover names its wind-up" `Quick test_a_takeover_names_its_windup;
          test_case "A status is not titled after a stat" `Quick test_a_status_is_not_titled_after_a_stat;
          test_case "A mechanism named after a stat is caught" `Quick test_a_mechanism_named_after_a_stat_is_caught;
          test_case "Gain and loss are two meanings" `Quick test_a_status_applied_as_gain_and_loss_is_two_meanings;
          test_case "The picture agrees with the direction" `Quick test_the_picture_agrees_with_the_direction;
          test_case "Every carrier of an application is found" `Quick test_every_carrier_of_an_application_is_found;
          test_case "A walk that finds nothing fails" `Quick test_a_walk_that_finds_nothing_fails;
          test_case "A doubled duration is rejected" `Quick test_a_doubled_duration_is_rejected;
          test_case "Only a damage tick can be drained" `Quick test_only_a_damage_tick_can_be_drained;
          test_case "A mark is one element that stays" `Quick test_a_mark_is_one_element_that_stays;
          test_case "A shared heal needs timed healing ticks" `Quick test_shared_heal;
          test_case "A passive uses the wound’s strength" `Quick test_passive_strength;
          test_case "A collapse takes a wound with a time of its own" `Quick test_a_collapse_takes_a_wound_with_a_time_of_its_own;
          test_case "A control status owns no duration" `Quick test_a_control_status_owns_no_duration;
          test_case "A factor on damage dealt" `Quick test_a_factor_on_damage_dealt;
          test_case "Only a called body hears its summoner" `Quick test_only_a_called_body_hears_its_summoner
        ] )
    ]
;;
