type dataset_error =
  { origin_location : string;
    file_path : string;
    error : Atdgen_runtime.Util.Validation.error option
  }

type dataset =
  { entity_index_container : Data.Entity_t.entity_index_container;
    definitions : (string * Data.Entity_t.entity_definition_internal) list;
    errors : dataset_error list
  }
[@@deriving fields]

let add_error origin_location file_path error dataset =
  match error with
  | None -> dataset
  | Some _ ->
    { dataset with errors = { origin_location; file_path; error } :: dataset.errors }
;;

let add_definition (file_path, definition) dataset =
  let truncated_file_path =
    Util.String.remove_before_prefix Config.Constants.json_sub_folder file_path
  in
  { dataset with definitions = (truncated_file_path, definition) :: dataset.definitions }
;;

let entity_reference_of_entity_definition
  (entity_definition : Data.Entity_t.entity_definition_internal)
  : Data.Common_t.entity_reference
  =
  match entity_definition with
  | `Weapon { id; owner; entity_type; key; version; _ }
  | `Skill { id; owner; entity_type; key; version; _ }
  | `Equipment { id; owner; entity_type; key; version; _ }
  | `Status { id; owner; entity_type; key; version; _ }
  | `Model { id; owner; entity_type; key; version; _ }
  | `Image { id; owner; entity_type; key; version; _ }
  | `Stat { id; owner; entity_type; key; version; _ }
  | `Quality { id; owner; entity_type; key; version; _ }
  | `AudioClip { id; owner; entity_type; key; version; _ }
  | `Sound { id; owner; entity_type; key; version; _ }
  | `DropTable { id; owner; entity_type; key; version; _ }
  | `Character { id; owner; entity_type; key; version; _ }
  | `Projectile { id; owner; entity_type; key; version; _ }
  | `Quest { id; owner; entity_type; key; version; _ }
  | `QuestDifficulty { id; owner; entity_type; key; version; _ }
  | `Anchor { id; owner; entity_type; key; version; _ }
  | `Stage { id; owner; entity_type; key; version; _ }
  | `SkillBook { id; owner; entity_type; key; version; _ }
  | `WeaponClass { id; owner; entity_type; key; version; _ }
  | `RoomPrefab { id; owner; entity_type; key; version; _ }
  | `Achievement { id; owner; entity_type; key; version; _ }
  | `Balance { id; owner; entity_type; key; version; _ }
  | `PersonalQuest { id; owner; entity_type; key; version; _ }
  | `PackTrait { id; owner; entity_type; key; version; _ }
  | `Curse { id; owner; entity_type; key; version; _ } ->
    { id; owner; entity_type; key; version }
;;

let take_definition (_, entity_definition) = entity_definition
let take_definitions dataset = List.map take_definition dataset.definitions

let extract_entity_reference_definition dataset : Data.Common_t.entity_reference list =
  List.map entity_reference_of_entity_definition @@ take_definitions dataset
;;

let extract_entity_reference_from_skill_entity
  Data.Skill_t.{ icon_reference; execution_root; releases_status; channel; _ }
  =
  let rec extract_entity_reference_from_skill_action_node
    (node : Data.Skill_t.skill_action_node_internal)
    : Data.Common_t.entity_reference list
    =
    match node with
    | `Sequence { children; _ } | `Parallel { children; _ } ->
      List.fold_left
        (fun acc child -> acc @ extract_entity_reference_from_skill_action_node child)
        []
        children
    | `Requirement { child; _ } -> extract_entity_reference_from_skill_action_node child
    | `Trap { child; _ } -> extract_entity_reference_from_skill_action_node child
    | `Animation _ -> []
    | `Sound { sound; _ } -> [ sound ]
    | `AttackVoice _ -> []
    | `Hit { hit_effect; _ } -> [ hit_effect.hit_sound ]
    | `Delay _ -> []
    | `Status { status_effect; _ } -> [ status_effect.status ]
    | `Summon { summon_entity; under; _ } ->
      summon_entity
      :: List.map (fun (e : Data.Effect_t.status_effect) -> e.status) (Option.value ~default:[] under)
    | `Bubble _ | `CallDrain _ -> []
    | `Cleanse _ | `Pull _ -> []
    | `Projectile { projectile; _ } -> [ projectile ]
    | `Move _ -> []
    | `Interrupt { on_interrupt; _ } ->
      Option.fold ~none:[] ~some:(fun (e : Data.Effect_t.status_effect) -> [ e.status ]) on_interrupt
  in
  [ icon_reference ]
  @ Option.to_list releases_status
  @ Option.to_list (Option.bind channel (fun (c : Data.Skill_t.skill_channel) -> c.hold_sound))
  @ extract_entity_reference_from_skill_action_node execution_root.child
;;

let extract_entity_reference_from_drop_table_entity
  Data.Drop_t.{ skill_book_drops; equipment_drops; weapon_drops; _ }
  =
  let extract_entity_from_drop acc (drop : Data.Drop_t.drop_internal) =
    match drop with
    | `Equipment { equipment; _ } -> equipment :: acc
    | `Weapon { weapon; _ } -> weapon :: acc
    | `SkillBook { skill_book; _ } -> skill_book :: acc
  in
  let extract_entity_from_drops (drops : Data.Drop_t.drop_internal list) =
    List.fold_left extract_entity_from_drop [] drops
  in
  extract_entity_from_drops skill_book_drops
  @ extract_entity_from_drops equipment_drops
  @ extract_entity_from_drops weapon_drops
;;

let extract_from_option_entity_reference o = Option.fold ~none:[] ~some:(fun x -> [ x ]) o

let extract_entity_reference_from_trigger_effect (e : Data.Trigger_t.trigger_effect)
  : Data.Common_t.entity_reference list
  =
  Option.fold ~none:[] ~some:(fun (h : Data.Effect_t.hit_effect) -> [ h.hit_sound ]) e.hit
  @ Option.fold ~none:[] ~some:(fun (s : Data.Effect_t.status_effect) -> [ s.status ]) e.status
  @ extract_from_option_entity_reference e.skill
  @ Option.fold ~none:[] ~some:(fun (s : Data.Trigger_t.trigger_summon) -> [ s.character ]) e.summon
  @ Option.fold
      ~none:[]
      ~some:(fun (s : Data.Trigger_t.trigger_spread) -> extract_from_option_entity_reference s.sound)
      e.spread
  @ Option.fold ~none:[] ~some:(fun (i : Data.Trigger_t.trigger_imbue) -> i.marks) e.imbue
  @ Option.fold ~none:[] ~some:(fun (c : Data.Trigger_t.trigger_collapse) -> [ c.status ]) e.collapse
  @ extract_from_option_entity_reference e.per_stack
;;

let extract_entity_reference_from_triggers
  (triggers : Data.Trigger_t.trigger list option)
  : Data.Common_t.entity_reference list
  =
  List.concat_map
    (fun (t : Data.Trigger_t.trigger) ->
       extract_from_option_entity_reference t.status
       @ List.concat_map extract_entity_reference_from_trigger_effect t.effects)
    (Option.value ~default:[] triggers)
;;

let extract_entity_reference_from_projectile_impact
  (impact : Data.Projectile_t.projectile_impact_internal)
  =
  match impact with
  | `Hit { hit_effect; _ } -> [ hit_effect.hit_sound ]
  | `Status { status_effect; _ } -> [ status_effect.status ]
;;

let extract_entity_reference_from_projectile_entity
  (projectile : Data.Projectile_t.projectile_internal)
  =
  let on_impact, on_end =
    match projectile with
    | `Homing { on_impact; on_end; _ }
    | `Straight { on_impact; on_end; _ }
    | `Arc { on_impact; on_end; _ }
    | `Beam { on_impact; on_end; _ } -> on_impact, on_end
    | `Closing { on_impact; _ } -> on_impact, []
  in
  let land_refs =
    match projectile with
    | `Arc { land_sound; _ } -> Option.to_list land_sound
    | `Homing _ | `Straight _ | `Beam _ | `Closing _ -> []
  in
  begin
    let impact_refs =
      List.concat_map extract_entity_reference_from_projectile_impact on_impact
    in
    let end_refs =
      List.concat_map extract_entity_reference_from_projectile_impact on_end
    in
    (* model_type is now an enum, not an entity reference *)
    impact_refs @ end_refs @ land_refs
  end
;;

let extract_entity_reference_from_spawn (spawn : Data.Spawn_t.spawn) =
  [ spawn.character; spawn.anchor ] @ Option.to_list spawn.assault
;;

let extract_entity_reference_from_quest_condition
  (condition : Data.Quest_t.quest_condition_internal)
  =
  match condition with
  | `KillSpecific { characters; _ } -> Option.value ~default:[] characters
  | `RemainingAtMost { characters; _ } -> characters
  | `LitAtLeast { anchors; _ } -> anchors
  | `PickQuest _
  | `Teleport _ -> []
  | `Escort { character; route; _ } -> character :: route
  | `Channel { anchors; spawns; _ } ->
    anchors @ List.concat_map extract_entity_reference_from_spawn spawns
;;

let extract_entity_reference_from_quest_action
  (action : Data.Quest_t.quest_action_internal)
  =
  match action with
  | `Spawn { spawn; _ }
  | `StartReinforcements { spawn; _ } -> extract_entity_reference_from_spawn spawn
  | `ActivateAnchor { anchor; _ }
  | `DeactivateAnchor { anchor; _ }
  | `ActivatePortalToQuestStage { anchor; _ } -> [ anchor ]
  | `ActivatePortalToStage { anchor; destination; remains_of; _ } ->
    anchor :: destination :: Option.value ~default:[] remains_of
  | `StartEscalation { nest; spawn; _ } -> [ nest; spawn ]
  | `StartDrains { anchor; spawn; call_anchor; flanker; flanker_arrives_under; _ } ->
    let arrival =
      Option.to_list flanker_arrives_under
      |> List.map (fun (arrival : Data.Quest_t.drain_arrival) -> arrival.status)
    in
    anchor :: spawn :: (Option.to_list call_anchor @ Option.to_list flanker @ arrival)
  | `SpawnAtRemains { character; remains_of; _ } -> [ character; remains_of ]
  | `Call { anchors; _ } -> anchors
  | `Rehome { character; anchor; _ } -> [ character; anchor ]
  | `QuietArea { anchor; fells; _ } -> anchor :: fells
  | `OfferItems { items; _ } -> items
  | `ApplyEffects { characters; effects; _ } ->
    characters @ List.map (fun (e : Data.Effect_t.status_effect) -> e.status) effects
  | `Message _
  | `EnableQuestBoardQuest _
  | `OpenGate _
  | `StopDrains _
  | `SetLight _ -> []
;;

let rec extract_entity_reference_from_quest_node
  (node : Data.Quest_t.quest_node_internal)
  =
  match node with
  | `Sequence { children; _ } | `Parallel { children; _ } ->
    List.concat_map extract_entity_reference_from_quest_node children
  | `Protect { character; child; _ } ->
    character :: extract_entity_reference_from_quest_node child
  | `Wait _ -> []
  | `Objective { condition; _ } -> extract_entity_reference_from_quest_condition condition
  | `Action { action; _ } -> extract_entity_reference_from_quest_action action
;;

let extract_entity_reference_from_quest_entity
  Data.Quest_t.{ difficulty; stage; root; _ }
  =
  difficulty :: stage :: extract_entity_reference_from_quest_node root
;;

(* The room prefabs a generator spec uses, in requirements and pins, what its locked gate wakes and the statuses of its
   ground effects (sewer, water, a maze's traps) *)
let extract_entity_reference_from_generator_spec (spec : Data.Generator_t.generator_spec) =
  List.filter_map (fun (r : Data.Generator_t.room_requirement) -> r.prefab) spec.requirements
  @ List.map
      (fun (p : Data.Generator_t.pinned_prefab) -> p.prefab)
      (Option.value spec.pinned ~default:[])
  @ (match spec.gates with
     | Some { locked = Some { wake }; _ } ->
       List.concat_map extract_entity_reference_from_spawn wake
     | _ -> [])
  @ List.concat_map
      (List.map (fun (e : Data.Generator_t.ground_effect) -> e.status))
      (List.filter_map
         (Option.map (fun (r : Data.Generator_t.water_rules) -> r.effects))
         [ spec.sewer; spec.water ]
       @ List.map
           (fun (t : Data.Generator_t.maze_trap) -> t.effects)
           (Option.value ~default:[]
              (Option.bind spec.maze (fun (m : Data.Generator_t.maze_rules) -> m.traps))))
;;

let rec extract_entity_reference_from_achievement_condition
  (c : Data.Achievement_t.achievement_condition_internal)
  =
  match c with
  | `Stat { subject; _ } -> extract_from_option_entity_reference subject
  | `Any { children; _ } | `All { children; _ } ->
    List.concat_map extract_entity_reference_from_achievement_condition children
;;

let extract_entity_reference_from_achievement (a : Data.Achievement_t.achievement_def) =
  extract_entity_reference_from_achievement_condition a.condition
  @ List.map (fun (u : Data.Achievement_t.unlock) -> u.target) a.rewards
;;

let extract_entity_reference_from_entity_definition
  (entity_definition : Data.Entity_t.entity_definition_internal)
  =
  match entity_definition with
  | `Weapon { entity; _ } ->
    [ entity.model_anchor_set.model_reference; entity.icon_reference ]
    @ extract_from_option_entity_reference entity.basic_attack
    @ Option.fold ~none:[] ~some:(fun (r : Data.Weapon_t.critical_against) ->
        extract_from_option_entity_reference r.status) entity.critical_against
    @ extract_entity_reference_from_triggers entity.triggers
  | `Skill { entity; _ } ->
    extract_entity_reference_from_skill_entity entity
    @ extract_entity_reference_from_triggers entity.triggers
  | `Equipment { entity; _ } ->
    [ entity.icon_reference ]
    @ extract_entity_reference_from_triggers entity.triggers
  | `SkillBook { entity; _ } -> [ entity.icon_reference ]
  | `Sound { entity; _ } ->
    entity.audio_references
    @ List.map
        (fun (layer : Data.Audio_t.kind_sound) -> layer.sound)
        (Option.value ~default:[] entity.kind_sounds)
  | `DropTable { entity; _ } -> extract_entity_reference_from_drop_table_entity entity
  | `Character { entity; _ } ->
    [ entity.drop_table ]
    @ extract_from_option_entity_reference entity.auto_attack
    @ extract_from_option_entity_reference entity.hurt_sound
    @ extract_from_option_entity_reference entity.death_sound
    @ extract_from_option_entity_reference entity.female_hurt_sound
    @ extract_from_option_entity_reference entity.female_death_sound
    @ extract_from_option_entity_reference entity.aggro_sound
    @ extract_from_option_entity_reference entity.attack_sound
    @ extract_from_option_entity_reference entity.leave_sound
    @ extract_from_option_entity_reference entity.call_sound
    @ entity.skills
    @ Option.value entity.starting_equipment ~default:[]
    @ Option.value entity.starting_weapons ~default:[]
    @ extract_from_option_entity_reference entity.first_personal_quest
    @ Option.value entity.personal_quests ~default:[]
    @ (match entity.enrage with
       | None -> []
       | Some { effects; closing_in; _ } ->
         List.map (fun (e : Data.Effect_t.status_effect) -> e.status) effects
         @ Option.fold
             ~none:[]
             ~some:(fun (c : Data.Character_t.closing_in) ->
               List.concat_map extract_entity_reference_from_trigger_effect c.effects)
             closing_in)
    @ (match entity.nest with
       | None -> []
       | Some { burst; _ } -> [ burst ])
    @ (match entity.division with
       | None -> []
       | Some { parts; _ } -> List.map (fun (p : Data.Character_t.division_part) -> p.character) parts)
  | `Projectile { entity; _ } -> extract_entity_reference_from_projectile_entity entity
  | `Quest { entity; _ } -> extract_entity_reference_from_quest_entity entity
  | `Stage { entity; _ } ->
    entity.anchors
    @ extract_from_option_entity_reference entity.thumbnail_reference
    @ extract_from_option_entity_reference entity.ambience
    @ (match entity.look with
       | Some { drain_warning = Some warning; _ } ->
         List.map (fun (s : Data.Stage_t.drain_sound) -> s.sound) warning.sounds
       | _ -> [])
    @ extract_from_option_entity_reference entity.quest
    @ List.concat_map
        (fun (z : Data.Stage_t.ground_zone) ->
          List.map (fun (e : Data.Generator_t.ground_effect) -> e.status) (Option.value z.effects ~default:[]))
        (Option.value entity.ground ~default:[])
    @ (match entity.generator with
       | None -> []
       | Some spec -> extract_entity_reference_from_generator_spec spec)
  | `Achievement { entity; _ } -> extract_entity_reference_from_achievement entity
  | `PersonalQuest { entity; _ } ->
    List.concat_map
      (fun (r : Data.Personal_quest_t.personal_reward) -> Option.value r.weapons ~default:[])
      entity.rewards
  | `Anchor { entity = `Merchant merchant; _ } -> [ merchant.keeper ]
  | `Anchor { entity = `Chest chest; _ } -> [ chest.guard ]
  | `Curse { entity; _ } ->
    List.concat_map
      (fun (e : Data.Curse_t.curse_effect) ->
        Option.fold ~none:[] ~some:(fun (p : Data.Curse_t.pack_traits) -> p.traits) e.pack_traits
        @ Option.to_list e.shell_status)
      entity.ranks
  | `PackTrait { entity; _ } ->
    let statuses (effects : Data.Effect_t.status_effect list) = List.map (fun (e : Data.Effect_t.status_effect) -> e.status) effects in
    Option.fold ~none:[] ~some:(fun (r : Data.Pack_trait_t.renewed_effects) -> statuses r.effects) entity.renew
    @ Option.fold ~none:[] ~some:(fun (b : Data.Pack_trait_t.low_health_effects) -> statuses b.effects) entity.below_health
  | `Balance { entity; _ } ->
    [ entity.player_character
    ; entity.starting_stage
    ; entity.delirium.quest
    ; entity.delirium.shrine.toll
    ; entity.delirium.shrine.boon
    ; entity.loot.personal_book
    ; entity.loot.reward_table
    ; entity.loot.gear_table
    ; entity.personal.oath_broken.status
    ]
    @ entity.elite.buffs
    @ List.concat_map
         (fun (f : Data.Balance_t.prefix_family) ->
           extract_entity_reference_from_triggers (Some (f.weapon_triggers @ f.step_triggers)))
         entity.prefix.families
    @ List.concat_map
        (fun (p : Data.Balance_t.passive) -> extract_entity_reference_from_triggers (Some p.triggers))
        entity.passives
  | `WeaponClass _
  | `RoomPrefab _
  | `Anchor _
  | `AudioClip _
  | `Quality _
  | `Stat _
  | `QuestDifficulty _
  | `Image _
  | `Model _ -> []
  | `Status { entity; _ } ->
    (match entity.mechanic with
     | `Swallow { carrier = Some e; _ } -> [ e.status ]
     | _ -> [])
    @
    extract_entity_reference_from_triggers entity.triggers
    @ List.concat_map
        (fun (p : Data.Status_t.patch) ->
          List.concat_map extract_entity_reference_from_trigger_effect p.effects)
        (Option.value entity.patches ~default:[])
    @ extract_from_option_entity_reference entity.apply_sound
    @ extract_from_option_entity_reference entity.death_casts
    @ extract_from_option_entity_reference entity.hold_sound
    @ extract_from_option_entity_reference entity.end_sound
;;

let extract_entity_reference dataset : Data.Common_t.entity_reference list =
  List.map extract_entity_reference_from_entity_definition @@ take_definitions dataset
  |> List.flatten
;;

(* Entity types enumerated directly by live runtime readers; comments name the Rust reader. *)
let reachability_root_types : Data.Common_t.entity_type list =
  [ `Quest (* fey-rs/crates/fey_core/src/quest/catalog.rs:QuestCatalog::from_entities *)
  ; `Achievement (* fey-rs/crates/fey_core/src/quest/catalog.rs:QuestCatalog::from_entities *)
  ; `QuestDifficulty (* fey-rs/crates/fey_core/src/quest/catalog.rs:QuestCatalog::from_entities *)
  ; `Quality (* fey-rs/crates/fey_core/src/data.rs:GameData::check_item_qualities *)
  ; `Stat (* fey-rs/crates/fey_core/src/data.rs:GameData::from_entities; StatRules::from_stats *)
  ; `Balance (* fey-rs/crates/fey_core/src/data.rs:GameData::from_entities; GameData::balance *)
  ; `Curse (* fey-rs/crates/fey_core/src/quest/catalog.rs:WorldData::from_entities; Curses::new *)
  ]
;;

(* Literal keys required in production, with their reader. Dev commands handle missing keys locally.
   The statuses, book and tables the game rules give
   are named by the balance and the curses (fey-rs#791), so they are reached through those references, not here. *)
let reachability_root_keys : (Data.Common_t.entity_type * string * string) list =
  [ `Skill, "SiphonBeam", "fey-rs/crates/fey_core/src/sim/persist.rs:saved_skill" ]
;;

let reachability_root_key_errors definitions =
  List.filter_map
    (fun (entity_type, key, reader) ->
       let exists =
         List.exists
           (fun definition ->
             let reference = entity_reference_of_entity_definition definition in
             reference.entity_type = entity_type && reference.key = key)
           definitions
       in
       if exists
       then None
       else
         Some
           (Printf.sprintf
              "Code-key root %s %s is missing; check its Rust reader cited in the roots table: %s"
              (Data.Common_j.string_of_entity_type entity_type)
              key
              reader))
    reachability_root_keys
;;

(* The learned-skill pool uses quality; SoundBook::build registers pack samples by id. *)
let reachability_property_root (definition : Data.Entity_t.entity_definition_internal) =
  match definition with
  | `Skill { entity; _ } -> entity.quality <> `None
  | `Sound { entity; _ } -> Option.is_some entity.pack_sample
  | _ -> false
;;

let is_reachability_root definition =
  let reference = entity_reference_of_entity_definition definition in
  List.mem reference.entity_type reachability_root_types
  || List.exists
       (fun (entity_type, key, _) -> entity_type = reference.entity_type && key = reference.key)
       reachability_root_keys
  || reachability_property_root definition
;;

let unreached_from_graph root_ids edges : Data.Common_t.entity_reference list =
  let refs = List.map fst edges in
  let rec walk seen = function
    | [] -> seen
    | id :: pending when List.mem id seen -> walk seen pending
    | id :: pending ->
      let targets =
        Option.value
          (List.find_map
             (fun ((reference : Data.Common_t.entity_reference), targets) ->
                if reference.id = id then Some (List.map (fun r -> r.Data.Common_t.id) targets) else None)
             edges)
          ~default:[]
      in
      walk (id :: seen) (targets @ pending)
  in
  let reached = walk [] root_ids in
  List.filter
    (fun (reference : Data.Common_t.entity_reference) -> not (List.mem reference.id reached))
    refs
;;

let reachability_edges definitions =
  List.map
    (fun definition ->
       let source = entity_reference_of_entity_definition definition in
       let references = extract_entity_reference_from_entity_definition definition in
       source, references)
    definitions
;;

let reachability_roots definitions =
  List.filter is_reachability_root definitions
  |> List.map entity_reference_of_entity_definition
;;

let unreached_entities_with_edges definitions edges : Data.Common_t.entity_reference list =
  let roots =
    reachability_roots definitions
  in
  unreached_from_graph (List.map (fun (r : Data.Common_t.entity_reference) -> r.id) roots) edges
;;

let unreached_entities dataset : Data.Common_t.entity_reference list =
  let definitions = take_definitions dataset in
  unreached_entities_with_edges definitions (reachability_edges definitions)
;;

let unreached_entity_errors dataset =
  unreached_entities dataset
  |> List.map (fun (reference : Data.Common_t.entity_reference) ->
       Printf.sprintf
         "%s %s is reached from no root: reference it from content, or remove it"
         (Data.Common_j.string_of_entity_type reference.entity_type)
         reference.key)
;;

let rec reference_ids_from_json = function
  | `Assoc fields ->
    let value name = List.assoc_opt name fields in
    let is_reference =
      match value "owner", value "type", value "key", value "version", value "id" with
      | Some (`String _), Some (`String _), Some (`String _), Some (`Int _), Some (`String id) ->
        Some id
      | _ -> None
    in
    Option.to_list is_reference
    @ List.concat_map (fun (_, child) -> reference_ids_from_json child) fields
  | `List values | `Tuple values -> List.concat_map reference_ids_from_json values
  | `Variant (_, value) -> Option.fold ~none:[] ~some:reference_ids_from_json value
  | `Null | `Bool _ | `Int _ | `Intlit _ | `Float _ | `String _ -> []
;;

let independent_reference_ids definition =
  let document =
    Yojson.Safe.from_string (Data.Entity_j.string_of_entity_definition_internal definition)
  in
  (* Ignore the top-level entity identity and scan its fields for embedded reference records. *)
  let children = match document with `Assoc fields -> List.map snd fields | _ -> [] in
  List.concat_map reference_ids_from_json children
;;

(* Guard the graph with a second scan of serialized entity JSON, independent of the reference
   extractor used to build the graph. *)
let unreached_set_closure_errors_with_edges dataset edges =
  let definitions = take_definitions dataset in
  let unreached_ids =
    List.map
      (fun (r : Data.Common_t.entity_reference) -> r.id)
      (unreached_entities_with_edges definitions edges)
  in
  let reached (source : Data.Common_t.entity_reference) = not (List.mem source.id unreached_ids) in
  definitions
  |> List.concat_map (fun definition ->
       let source = entity_reference_of_entity_definition definition in
       if not (reached source)
       then []
       else
         independent_reference_ids definition
         |> List.filter_map (fun target_id ->
              if not (List.mem target_id unreached_ids)
              then None
              else
                match
                  List.find_opt
                    (fun target ->
                       (entity_reference_of_entity_definition target).id = target_id)
                    definitions
                with
                | None -> None
                | Some target ->
                  let target = entity_reference_of_entity_definition target in
                  Some
                    (Printf.sprintf
                       "Missing reachability edge: %s %s -> %s %s"
                       (Data.Common_j.string_of_entity_type source.entity_type)
                       source.key
                       (Data.Common_j.string_of_entity_type target.entity_type)
                       target.key)))
;;

let unreached_set_is_closed_with_edges dataset edges =
  unreached_set_closure_errors_with_edges dataset edges = []
;;

let unreached_set_closure_errors dataset =
  let definitions = take_definitions dataset in
  unreached_set_closure_errors_with_edges dataset (reachability_edges definitions)
;;

let unreached_set_is_closed dataset = unreached_set_closure_errors dataset = []
;;
;;

let contains_error dataset =
  List.exists (fun { error; _ } -> error <> None) dataset.errors
;;

let generate_indices dataset : dataset =
  let open Digestif in
  let generate_index
    ((file_path, entity_definition) : string * Data.Entity_t.entity_definition_internal)
    =
    let hash =
      SHA1.digest_string
        (Data.Entity_j.string_of_entity_definition_internal entity_definition)
      |> SHA1.to_hex
    in
    (* TODO: Move back to linear indices, this is for hotreload only when a new entity is added *)
    let index_string =
      SHA1.digest_string file_path |> SHA1.to_raw_string |> Base.Bytes.of_string
    in
    let index =
      Base.Bytes.unsafe_get_int64 index_string 0
      |> Base.Int64.to_int32_trunc
      |> Base.Int32.to_int_exn
      |> Base.abs
    in
    Data.Entity_t.
      { index;
        reference = entity_reference_of_entity_definition entity_definition;
        file_path;
        hash
      }
  in
  let rec handle_collisions o (indices : Data.Entity_t.entity_index list) =
    match indices with
    | [] -> []
    | first :: second :: tl ->
      let offset = if first.index >= second.index then o + 1 else o in
      first
      :: handle_collisions offset ({ second with index = second.index + offset } :: tl)
    | tl -> tl
  in
  let indices =
    List.map generate_index dataset.definitions
    |> List.sort Data.Entity_t.(fun a b -> compare a.index b.index)
    |> handle_collisions 0
  in
  { dataset with entity_index_container = { indices } }
;;
