open Dataset

let print_validation_error error =
  match error with
  | Some error -> Io.print_error @@ Atdgen_runtime.Util.Validation.string_of_error error
  | None -> ignore ()
;;

let file_pattern_invalid file_path dataset =
  add_error
    __LOC__
    file_path
    (Some
       (Atdgen_runtime.Util.Validation.error
          ~msg:
            ("Invalid file pattern: "
             ^ file_path
             ^ ". Expected: <entity>.<entity_type>.json")
          [ `Field "file_pattern" ]))
    dataset
;;

let error_while_processing_file file_path dataset e =
  add_error
    __LOC__
    file_path
    (Some
       (Atdgen_runtime.Util.Validation.error
          ~msg:("Error while processing file: " ^ file_path ^ ". " ^ Printexc.to_string e)
          [ `Field "file_processing" ]))
    dataset
;;

let unexpected_error_while_processing_directory dir dataset e =
  add_error
    __LOC__
    dir
    (Some
       (Atdgen_runtime.Util.Validation.error
          ~msg:("Unexpected error: " ^ Printexc.to_string e)
          [ `Field "unexpected" ]))
    dataset
;;

let validate_entity_definition file_path dataset =
  let json = Io.read_file file_path in
  let entity_definition = Data.Entity_j.entity_definition_internal_of_string json in
  let e = Data.Entity_v.validate_entity_definition_internal [] entity_definition in
  dataset
  |> add_definition (file_path, entity_definition)
  |> add_error __LOC__ file_path e
;;

(* Every anchor must be owned by exactly one stage: an orphan anchor is dead data,
   and two stages sharing an anchor would fight over its transform/lifecycle *)
let anchor_ownership_error_messages definitions =
  let anchor_references =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Anchor _ -> Some (Dataset.entity_reference_of_entity_definition definition)
        | _ -> None)
      definitions
  in
  let stage_anchor_references =
    List.concat_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Stage { entity; _ } -> entity.anchors
        | _ -> [])
      definitions
  in
  List.filter_map
    (fun anchor_reference ->
      let owner_count =
        List.length (List.filter (fun r -> r = anchor_reference) stage_anchor_references)
      in
      if owner_count = 1
      then None
      else
        Some
          (Printf.sprintf
             "Anchor must be owned by exactly one stage (owned by %d): %s"
             owner_count
             (Data.Common_j.string_of_entity_reference anchor_reference)))
    anchor_references
;;

(* A quest may only use anchors owned by its bound stage *)
let quest_anchor_subset_error_messages definitions =
  let stage_anchors_by_reference =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Stage { entity; _ } ->
          Some (Dataset.entity_reference_of_entity_definition definition, entity.anchors)
        | _ -> None)
      definitions
  in
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Quest { entity; _ } ->
        let quest_reference = Dataset.entity_reference_of_entity_definition definition in
        let quest_anchors =
          Dataset.extract_entity_reference_from_quest_node entity.root
          |> List.filter (fun (r : Data.Common_t.entity_reference) ->
            r.entity_type = `Anchor)
        in
        (match List.assoc_opt entity.stage stage_anchors_by_reference with
         | None -> []
         (* missing stage definition is already reported by the generic reference check *)
         | Some stage_anchors ->
           List.filter_map
             (fun anchor ->
               if List.mem anchor stage_anchors
               then None
               else
                 Some
                   (Printf.sprintf
                      "Quest %s uses anchor %s that is not owned by its stage %s"
                      (Data.Common_j.string_of_entity_reference quest_reference)
                      (Data.Common_j.string_of_entity_reference anchor)
                      (Data.Common_j.string_of_entity_reference entity.stage)))
             quest_anchors)
      | _ -> [])
    definitions
;;

(* A Channel objective uses Zone anchors (the place a player stands in to interact) *)
let interact_error_messages definitions =
  let is_zone reference =
    List.exists
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Anchor { entity = `Zone _; _ } ->
          Dataset.entity_reference_of_entity_definition definition = reference
        | _ -> false)
      definitions
  in
  let rec interact_anchors (node : Data.Quest_t.quest_node_internal) =
    match node with
    | `Sequence { children; _ } | `Parallel { children; _ } ->
      List.concat_map interact_anchors children
    | `Protect { child; _ } -> interact_anchors child
    | `Objective { condition = `Channel { anchors; _ }; _ } -> anchors
    | `Objective _ | `Action _ | `Wait _ -> []
  in
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Quest { entity; _ } ->
        List.filter_map
          (fun anchor ->
            if is_zone anchor
            then None
            else
              Some
                (Printf.sprintf
                   "Quest %s interacts with anchor %s, which is not a Zone"
                   (Data.Common_j.string_of_entity_reference
                      (Dataset.entity_reference_of_entity_definition definition))
                   (Data.Common_j.string_of_entity_reference anchor)))
          (interact_anchors entity.root)
      | _ -> [])
    definitions
;;

(* Every (objective name, character) an Escort objective of a quest names *)
let escorted_characters definitions =
  let rec walk (node : Data.Quest_t.quest_node_internal) =
    match node with
    | `Sequence { children; _ } | `Parallel { children; _ } -> List.concat_map walk children
    | `Protect { child; _ } -> walk child
    | `Objective { condition = `Escort { character; _ }; name; _ } -> [ name, character ]
    | `Objective _ | `Action _ | `Wait _ -> []
  in
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Quest { entity; _ } -> walk entity.root
      | _ -> [])
    definitions
;;

(* A traveller needs a mobile, non-ambient body: not a structure, a nest or an ambient creature *)
let escort_character_errors definitions =
  let invalid =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Character { entity; _ } as definition
          when entity.Data.Character_t.structure = Some true
               || entity.ambient = Some true
               || Option.is_some entity.nest ->
          Some (Dataset.entity_reference_of_entity_definition definition)
        | _ -> None)
      definitions
  in
  List.filter_map
    (fun (name, character) ->
      if List.mem character invalid
      then
        Some
          (Printf.sprintf
             "Escort %s requires a mobile, non-ambient character: %s"
             name
             (Data.Common_j.string_of_entity_reference character))
      else None)
    (escorted_characters definitions)
;;

(* Every spawn a quest's actions make: its Spawn actions and the groups its StartReinforcements send *)
let rec quest_spawns (node : Data.Quest_t.quest_node_internal) =
  match node with
  | `Sequence { children; _ } | `Parallel { children; _ } ->
    List.concat_map quest_spawns children
  | `Protect { child; _ } -> quest_spawns child
  | `Action { action = `Spawn { spawn; _ } | `StartReinforcements { spawn; _ }; _ } -> [ spawn ]
  | `Action _ | `Objective _ | `Wait _ -> []
;;

(* Whether the character [reference] names is hostile to the party, read from the Balance entity's
   faction_relations as fey_core's [Relations::hostile_to_party] reads them: a pair holds both ways, a
   faction is its own friend, an unlisted pair is neutral, an absent faction is Neutral. No Balance: nothing
   is hostile *)
let hostile_to_party definitions =
  let relations =
    List.concat_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Balance { entity; _ } -> entity.Data.Balance_t.faction_relations
        | _ -> [])
      definitions
  in
  let hostile faction =
    faction <> `Adventurers
    && List.exists
         (fun (pair : Data.Balance_t.faction_relation) ->
           pair.relation = `Hostile
           && ((pair.a = `Adventurers && pair.b = faction) || (pair.b = `Adventurers && pair.a = faction)))
         relations
  in
  fun reference ->
    List.exists
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Character { entity; _ } ->
          hostile (Option.value entity.Data.Character_t.faction ~default:`Neutral)
          && Dataset.entity_reference_of_entity_definition definition = reference
        | _ -> false)
      definitions
;;

(* Tier eligibility also counts the groups emitted by Channel objectives *)
let rec tier_quest_spawns (node : Data.Quest_t.quest_node_internal) =
  match node with
  | `Sequence { children; _ } | `Parallel { children; _ } ->
    List.concat_map tier_quest_spawns children
  | `Protect { child; _ } -> tier_quest_spawns child
  | `Objective { condition = `Channel { spawns; _ }; _ } -> spawns
  | `Action _ as node -> quest_spawns node
  | `Objective _ | `Wait _ -> []
;;

let tiered_quest_spawn_error_messages definitions =
  let has_tier reference =
    List.exists
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `QuestDifficulty { entity = { tier = Some _; _ }; _ } ->
          Dataset.entity_reference_of_entity_definition definition = reference
        | _ -> false)
      definitions
  in
  let hostile = hostile_to_party definitions in
  List.filter_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Quest { entity; _ } when has_tier entity.difficulty ->
        let hostile_spawns = List.filter (fun (s : Data.Spawn_t.spawn) -> hostile s.character) (tier_quest_spawns entity.root) in
        if hostile_spawns <> [] && not (List.exists (fun (s : Data.Spawn_t.spawn) -> s.tier_adds = Some true) hostile_spawns)
        then
          Some
            (Printf.sprintf
               "Quest %s has hostile spawns and is played on tiers, but no spawn is flagged for tier adds"
               (Data.Common_j.string_of_entity_reference
                  (Dataset.entity_reference_of_entity_definition definition)))
        else None
      | _ -> None)
    definitions
;;

(* What a quest sets at an anchor, for the patrol spawn points (fey-rs #541): its one-time spawns (Spawn actions and
   the groups of Channel objectives), and the anchors of what spawns again and again (reinforcements, drains) *)
let rec spawns_and_repeaters (node : Data.Quest_t.quest_node_internal) =
  match node with
  | `Sequence { children; _ } | `Parallel { children; _ } ->
    List.fold_left
      (fun (spawns, repeaters) child ->
        let more, again = spawns_and_repeaters child in
        spawns @ more, repeaters @ again)
      ([], [])
      children
  | `Protect { child; _ } -> spawns_and_repeaters child
  | `Action { action = `Spawn { spawn; _ }; _ } -> [ spawn ], []
  | `Action { action = `StartReinforcements { spawn; _ }; _ } -> [], [ "reinforcements", spawn.anchor ]
  | `Action { action = `StartDrains { anchor; call_anchor; _ }; _ } ->
    [], ("drains", anchor) :: Option.to_list (Option.map (fun a -> "drains", a) call_anchor)
  | `Objective { condition = `Channel { spawns; _ }; _ } -> spawns, []
  | `Action _ | `Objective _ | `Wait _ -> [], []
;;

let rec quest_actions (node : Data.Quest_t.quest_node_internal) =
  match node with
  | `Sequence { children; _ } | `Parallel { children; _ } ->
    List.concat_map quest_actions children
  | `Protect { child; _ } -> quest_actions child
  | `Action { action; _ } -> [ action ]
  | `Objective _ | `Wait _ -> []
;;

(* Starts may replace the spawn and supply, but share the stage's timing and distances. *)
let drain_errors (definitions : Data.Entity_t.entity_definition_internal list) =
  let starts root =
    List.filter_map (function `StartDrains d -> Some d | _ -> None) (quest_actions root)
  in
  let tuning (d : Data.Quest_t.quest_action_start_drains) =
    d.warning_ticks, d.quiet_ticks, d.wake_radius, d.call_reach, d.flank_reach, d.flank_min_gap
  in
  let rules = Hashtbl.create 8 in
  let conflicts = List.concat_map (fun (definition : Data.Entity_t.entity_definition_internal) -> match definition with
    | `Quest { Data.Entity_t.entity = q; _ } ->
      List.filter_map (fun d ->
        let key = q.Data.Quest_t.stage.id in
        match Hashtbl.find_opt rules key with
        | None -> Hashtbl.add rules key d; None
        | Some other when tuning other = tuning d -> None
        | Some _ -> Some (key ^ ": conflicting StartDrains tuning")) (starts q.root)
    | _ -> []) definitions
  in
  let offsets = List.filter_map (fun (definition : Data.Entity_t.entity_definition_internal) -> match definition with
    | `Stage { Data.Entity_t.id; entity = { look = Some { drain_warning = Some w; _ }; _ }; _ } ->
      (match Hashtbl.find_opt rules id with
       | None -> Some (id ^ ": drain warning without StartDrains")
       | Some d ->
         let late (s : Data.Stage_t.drain_sound) =
           List.exists (fun tick -> tick >= d.warning_ticks) s.offset_ticks
         in
         if List.exists late w.sounds then Some (id ^ ": drain sound must precede the pour")
         else None)
    | _ -> None) definitions
  in
  conflicts @ offsets
;;

let quest_rehomes node =
  List.filter_map
    (function `Rehome { Data.Quest_t.character; anchor; _ } -> Some (character, anchor) | _ -> None)
    (quest_actions node)
;;

let escalation_error_messages definitions =
  let nests =
    List.filter_map
      (fun (d : Data.Entity_t.entity_definition_internal) ->
        match d with
        | `Character { entity = { nest = Some _; _ }; _ } ->
          Some (Dataset.entity_reference_of_entity_definition d)
        | _ -> None)
      definitions
  in
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Quest { entity; key; _ } ->
        List.filter_map
          (fun (action : Data.Quest_t.quest_action_internal) ->
            match action with
            | `StartEscalation a when not (List.mem a.nest nests) ->
              Some (Printf.sprintf "Quest %s StartEscalation requires a character with a nest block: %s"
                      key a.nest.id)
            | _ -> None)
          (quest_actions entity.root)
      | _ -> [])
    definitions
;;

(* A Rehome sends an animal (a character with skittish) to the area of a SpawnPoint that has a radius *)
let rehome_error_messages definitions =
  let is_animal reference =
    List.exists
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Character { entity; _ } ->
          Option.is_some entity.Data.Character_t.skittish
          && Dataset.entity_reference_of_entity_definition definition = reference
        | _ -> false)
      definitions
  in
  let is_area reference =
    List.exists
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Anchor { entity = `SpawnPoint { radius = Some _; _ }; _ } ->
          Dataset.entity_reference_of_entity_definition definition = reference
        | _ -> false)
      definitions
  in
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Quest { entity; _ } ->
        let quest =
          Data.Common_j.string_of_entity_reference
            (Dataset.entity_reference_of_entity_definition definition)
        in
        List.concat_map
          (fun (character, anchor) ->
            (if is_animal character
             then []
             else
               [ Printf.sprintf
                   "Quest %s rehomes %s, which has no skittish behaviour"
                   quest
                   (Data.Common_j.string_of_entity_reference character) ])
            @
            if is_area anchor
            then []
            else
              [ Printf.sprintf
                  "Quest %s rehomes to anchor %s, which is not a SpawnPoint with a radius"
                  quest
                  (Data.Common_j.string_of_entity_reference anchor) ])
          (quest_rehomes entity.root)
      | _ -> [])
    definitions
;;

(* A spawn "set on the party" (target_adventurer_on_spawn) must be of a character hostile to it: an animal or a ward
   is never sent at the party *)
let aggro_spawn_error_messages definitions =
  let hostile_to_party = hostile_to_party definitions in
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Quest { entity; _ } ->
        let quest =
          Data.Common_j.string_of_entity_reference
            (Dataset.entity_reference_of_entity_definition definition)
        in
        List.filter_map
          (fun (spawn : Data.Spawn_t.spawn) ->
            if spawn.target_adventurer_on_spawn && not (hostile_to_party spawn.character)
            then
              Some
                (Printf.sprintf
                   "Quest %s sends %s at the party (target_adventurer_on_spawn), which is not hostile to it"
                   quest
                   (Data.Common_j.string_of_entity_reference spawn.character))
            else None)
          (quest_spawns entity.root)
      | _ -> [])
    definitions
;;

let is_ambient_character definitions reference =
  List.exists
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Character { entity; _ } ->
        entity.Data.Character_t.ambient = Some true
        && Dataset.entity_reference_of_entity_definition definition = reference
      | _ -> false)
    definitions
;;

(* Background life is spawned on the area of a SpawnPoint with a radius and no team: a [team] anchor is where the party
   appears (the engine reads it as a PlayerSpawn, which moves the arrival point and the director's wave spots), and a
   point without a radius pins the animals to one spot *)
let ambient_spawn_error_messages definitions =
  let is_ambient = is_ambient_character definitions in
  let is_open_area reference =
    List.exists
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Anchor { entity = `SpawnPoint { radius = Some _; team = None; _ }; _ } ->
          Dataset.entity_reference_of_entity_definition definition = reference
        | _ -> false)
      definitions
  in
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Quest { entity; _ } ->
        let quest =
          Data.Common_j.string_of_entity_reference
            (Dataset.entity_reference_of_entity_definition definition)
        in
        List.filter_map
          (fun (spawn : Data.Spawn_t.spawn) ->
            if is_ambient spawn.character && not (is_open_area spawn.anchor)
            then
              Some
                (Printf.sprintf
                   "Quest %s spawns %s at anchor %s, which is not a SpawnPoint with a radius and no team"
                   quest
                   (Data.Common_j.string_of_entity_reference spawn.character)
                   (Data.Common_j.string_of_entity_reference spawn.anchor))
            else None)
          (quest_spawns entity.root)
      | _ -> [])
    definitions
;;

(* The ground the party is given around what it uses (the stage keeps decor and scenery off it: [Shared.decor_clearance]). A zone's footprint is its own radius; a monster spawn point is not the party's *)
let party_footprint (anchor : Data.Anchor_t.anchor_internal) =
  let clearance = Shared.decor_clearance in
  match anchor with
  | `Zone { radius; _ } -> Some radius
  | `SpawnPoint { team = Some _; _ } -> Some clearance
  | `SpawnPoint _ -> None
  | `Portal _ | `QuestBoard _ | `LampPost _ | `HealingShrine _ | `SacrificeShrine _ | `Lever _ | `Merchant _
  | `Chest _ -> Some clearance
;;

let anchor_transform (anchor : Data.Anchor_t.anchor_internal) =
  match anchor with
  | `Zone a -> a.transform
  | `SpawnPoint a -> a.transform
  | `Portal a -> a.transform
  | `QuestBoard a -> a.transform
  | `LampPost a -> a.transform
  | `HealingShrine a -> a.transform
  | `SacrificeShrine a -> a.transform
  | `Lever a -> a.transform
  | `Merchant a -> a.transform
  | `Chest a -> a.transform
;;

(* The area animals live in (the anchor of an ambient spawn, the target of a Rehome) holds nothing the party uses of
   its own stage: no portal, board, lamp, shrine, lever, merchant, chest, zone or party spawn point within the disc
   grown by that anchor's footprint. A flight may cross anything; this is where they stroll *)
let animal_area_error_messages definitions =
  let name = Data.Common_j.string_of_entity_reference in
  let area_references =
    List.concat_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Quest { entity; _ } ->
          List.filter_map
            (fun (spawn : Data.Spawn_t.spawn) ->
              if is_ambient_character definitions spawn.character then Some spawn.anchor else None)
            (quest_spawns entity.root)
          @ List.map snd (quest_rehomes entity.root)
        | _ -> [])
      definitions
  in
  let anchors =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Anchor { entity; _ } -> Some (Dataset.entity_reference_of_entity_definition definition, entity)
        | _ -> None)
      definitions
  in
  let distance a b =
    let a = (anchor_transform a).position
    and b = (anchor_transform b).position in
    Float.hypot (a.x -. b.x) (a.z -. b.z)
  in
  let holds stage (area_reference, area, radius) (reference, other) =
    match party_footprint other with
    | Some footprint when reference <> area_reference && distance area other < radius +. footprint ->
      Some
        (Printf.sprintf
           "Stage %s: the animal area %s (radius %.1f) holds %s, which the party uses (%.1f away, within %.1f of its own footprint)"
           stage (name area_reference) radius (name reference) (distance area other) footprint)
    | _ -> None
  in
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Stage { entity; _ } ->
        let stage = name (Dataset.entity_reference_of_entity_definition definition) in
        let own =
          List.filter_map
            (fun reference -> Option.map (fun a -> reference, a) (List.assoc_opt reference anchors))
            entity.anchors
        in
        let areas =
          List.filter_map
            (fun (reference, (anchor : Data.Anchor_t.anchor_internal)) ->
              match anchor with
              | `SpawnPoint { radius = Some radius; _ } when List.mem reference area_references ->
                Some (reference, anchor, radius)
              | _ -> None)
            own
        in
        List.concat_map (fun area -> List.filter_map (holds stage area) own) areas
      | _ -> [])
    definitions
;;

(* The generator binding of an anchor of any kind *)
let anchor_binding_of (entity : Data.Anchor_t.anchor_internal) =
  match entity with
  | `Zone a -> a.binding
  | `SpawnPoint a -> a.binding
  | `Portal a -> a.binding
  | `LampPost a -> a.binding
  | `HealingShrine a -> a.binding
  | `SacrificeShrine a -> a.binding
  | `Lever a -> a.binding
  | `Chest a -> a.binding
  | `QuestBoard _ | `Merchant _ -> None
;;

(* A chest's guard is a SpawnPoint anchor of the chest's own stage; on a generated stage the chest is bound to the Chest
   slot and its guard to the ChestGuard slot, so the guards stand in the chest's room *)
let chest_error_messages definitions =
  let name = Data.Common_j.string_of_entity_reference in
  let stages =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Stage { entity; _ } -> Some (Dataset.entity_reference_of_entity_definition definition, entity.anchors)
        | _ -> None)
      definitions
  in
  let anchors =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Anchor { entity; _ } -> Some (Dataset.entity_reference_of_entity_definition definition, entity)
        | _ -> None)
      definitions
  in
  let slot_of reference =
    Option.bind (List.assoc_opt reference anchors) (fun entity ->
      Option.map (fun (b : Data.Generator_t.anchor_binding) -> b.slot) (anchor_binding_of entity))
  in
  let is_chest reference =
    match List.assoc_opt reference anchors with
    | Some (`Chest _) -> true
    | _ -> false
  in
  (* the guard mark is the stage's, so a second chest would lock the first *)
  let more_than_one =
    List.filter_map
      (fun (stage, stage_anchors) ->
        if List.length (List.filter is_chest stage_anchors) > 1
        then Some (Printf.sprintf "Stage %s: more than one chest" (name stage))
        else None)
      stages
  in
  more_than_one
  @ List.concat_map
    (fun (reference, (entity : Data.Anchor_t.anchor_internal)) ->
      match entity with
      | `Chest chest ->
        let guard = chest.guard in
        let is_spawn_point =
          match List.assoc_opt guard anchors with
          | Some (`SpawnPoint _) -> true
          | _ -> false
        in
        if not is_spawn_point
        then [ Printf.sprintf "Chest %s: its guard %s is not a SpawnPoint anchor" (name reference) (name guard) ]
        else if
          not (List.exists (fun (_, s) -> List.mem reference s && List.mem guard s) stages)
        then
          [ Printf.sprintf
              "Chest %s: its guard %s is not an anchor of the same stage"
              (name reference)
              (name guard)
          ]
        else if chest.binding <> None && (slot_of reference <> Some `Chest || slot_of guard <> Some `ChestGuard)
        then
          [ Printf.sprintf
              "Chest %s: on a generated stage it is bound to the Chest slot and its guard %s to the ChestGuard slot"
              (name reference)
              (name guard)
          ]
        else []
      | _ -> [])
    anchors
;;

let room_prefabs definitions =
  List.filter_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `RoomPrefab { entity; _ } -> Some (Dataset.entity_reference_of_entity_definition definition, entity)
      | _ -> None)
    definitions
;;

(* The generator kind and the slots of a prefab of [prefabs], as Mapgen_check asks for them *)
let prefab_slots prefabs reference =
  Option.map
    (fun (p : Data.Room_prefab_t.room_prefab) ->
      p.generator, List.map (fun (s : Data.Room_prefab_t.prefab_slot) -> s.slot) p.slots)
    (List.assoc_opt reference prefabs)
;;

(* The guard anchors of the chests the party may skip: a chest is a bonus in a side room, unless its stage's generator
   lays it in the boss's room, which every party reaches. A hand-made stage's chest is always a bonus. *)
let bonus_chest_guards definitions =
  let prefab = prefab_slots (room_prefabs definitions) in
  let anchors_of_boss_chests =
    List.concat_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Stage { entity = { generator = Some spec; anchors; _ }; _ }
          when Mapgen_check.slot_in_every_room ~prefab spec `ChestGuard `Boss -> anchors
        | _ -> [])
      definitions
  in
  List.filter_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Anchor { entity = `Chest { guard; _ }; _ } when not (List.mem guard anchors_of_boss_chests) -> Some guard
      | _ -> None)
    definitions
;;

(* A KillSpecific objective is only completable if enough characters of the
   required types (and definitions, when it names any) are spawned by actions that are not strictly after it in
   execution order. Sequence children run in order; Parallel branches run
   concurrently, so every spawn inside the same concurrent subtree counts. *)
let quest_completability_error_messages definitions =
  let character_type_by_reference =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Character { entity; _ } ->
          Some
            ( Dataset.entity_reference_of_entity_definition definition,
              entity.Data.Character_t.character_type )
        | _ -> None)
      definitions
  in
  let min_anchors_by_reference =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Anchor { entity; _ } ->
          (match anchor_binding_of entity with
           | Some { every = Some true; min_count = Some n; _ } ->
             Some (Dataset.entity_reference_of_entity_definition definition, n)
           | _ -> None)
        | _ -> None)
      definitions
  in
  (* a quest may spawn monsters at a bonus chest's guard anchor, but no objective may need them *)
  let guard_anchors = bonus_chest_guards definitions in
  let counts_at character anchor count =
    match List.assoc_opt character character_type_by_reference with
    (* a missing character definition is reported by the generic reference check *)
    | None -> []
    | Some _ when List.mem anchor guard_anchors -> []
    | Some character_type ->
      let anchors =
        Option.value (List.assoc_opt anchor min_anchors_by_reference) ~default:1
      in
      [ character, character_type, count * anchors ]
  in
  let spawn_counts (spawn : Data.Spawn_t.spawn) =
    counts_at spawn.character spawn.anchor spawn.spawn_count
  in
  let action_spawn_counts (action : Data.Quest_t.quest_action_internal) =
    match action with
    | `Spawn { spawn; _ } -> spawn_counts spawn
    (* the least a drain pours: its fewest batches of the smallest size *)
    | `StartDrains { spawn; anchor; batch; batches; _ } ->
      counts_at spawn anchor (batch.min * batches.min)
    (* one rises where the other fell *)
    | `SpawnAtRemains { character; _ } ->
      Option.to_list
        (Option.map
           (fun character_type -> character, character_type, 1)
           (List.assoc_opt character character_type_by_reference))
    | _ -> []
  in
  let rec subtree_spawns (node : Data.Quest_t.quest_node_internal) =
    match node with
    | `Action { action; _ } -> action_spawn_counts action
    | `Sequence { children; _ } -> List.concat_map subtree_spawns children
    | `Parallel { children; _ } -> List.concat_map subtree_spawns children
    | `Protect { child; _ } -> subtree_spawns child
    | `Objective _ | `Wait _ -> []
  in
  let available_count character_types characters available =
    List.fold_left
      (fun acc (character, character_type, count) ->
        if List.mem character_type character_types
           && Option.fold ~none:true ~some:(List.mem character) characters
        then acc + count
        else acc)
      0
      available
  in
  let rec walk quest_reference (node : Data.Quest_t.quest_node_internal) available =
    match node with
    | `Action _ | `Wait _ -> []
    | `Objective { condition; name; id; _ } ->
      (match condition with
       | `KillSpecific { Data.Quest_t.character_types; characters; amount; _ } ->
         let spawned = available_count character_types characters available in
         if spawned >= amount
         then []
         else
           [ Printf.sprintf
               "Quest %s is not completable: objective '%s' (id %d) requires %d \
                kill(s) of %s but only %d spawn(s) precede it"
               (Data.Common_j.string_of_entity_reference quest_reference)
               name
               id
               amount
               (String.concat
                  "/"
                  (List.map Data.Character_j.string_of_character_type character_types))
               spawned ]
       | _ -> [])
    | `Sequence { children; _ } ->
      let _, errors =
        List.fold_left
          (fun (available, errors) child ->
            let errors = errors @ walk quest_reference child available in
            available @ subtree_spawns child, errors)
          (available, [])
          children
      in
      errors
    | `Parallel { children; _ } ->
      let concurrent = available @ List.concat_map subtree_spawns children in
      List.concat_map (fun child -> walk quest_reference child concurrent) children
    | `Protect { child; _ } ->
      walk quest_reference child (available @ subtree_spawns child)
  in
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Quest { entity; _ } ->
        let quest_reference = Dataset.entity_reference_of_entity_definition definition in
        walk quest_reference entity.Data.Quest_t.root []
      | _ -> [])
    definitions
;;

(* Rarity order of a quality; None (a bare item) is below every tier *)
let quality_rank (q : Data.Quality_t.quality_type) =
  match q with
  | `None -> 0
  | `Common -> 1
  | `Uncommon -> 2
  | `Rare -> 3
  | `Epic -> 4
  | `Legendary -> 5
;;

let monster_rank_order (r : Data.Character_t.monster_rank) =
  match r with
  | `Normal -> 0
  | `Strong -> 1
  | `Boss -> 2
;;

(* Drop tables: every item entry of a table with a rarity curve has a rarity (not quality None), every
   guarantee can be met by some entry that a monster of that rank may drop, and every monster an entry's
   gate names is a character hostile to the party *)
let drop_table_error_messages definitions =
  let is_monster = hostile_to_party definitions in
  let qualities =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        let reference = Dataset.entity_reference_of_entity_definition definition in
        match definition with
        | `Equipment { entity; _ } -> Some (reference, entity.Data.Equipment_t.quality)
        | `Weapon { entity; _ } -> Some (reference, entity.Data.Weapon_t.quality)
        | `SkillBook { entity; _ } -> Some (reference, entity.Data.Skill_book_t.quality)
        | _ -> None)
      definitions
  in
  (* kind, reference, gate of every item entry *)
  let entries (t : Data.Drop_t.drop_table) =
    List.filter_map
      (fun (d : Data.Drop_t.drop_internal) ->
        match d with
        | `Equipment e -> Some (`Equipment, e.equipment, e.gate)
        | `Weapon w -> Some (`Weapon, w.weapon, w.gate)
        | `SkillBook s -> Some (`SkillBook, s.skill_book, s.gate)
        )
      (t.equipment_drops @ t.weapon_drops @ t.skill_book_drops)
  in
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `DropTable { entity; _ } ->
        let name =
          Data.Common_j.string_of_entity_reference
            (Dataset.entity_reference_of_entity_definition definition)
        in
        let quality_of r = List.assoc_opt r qualities in
        let curve_errors =
          match entity.Data.Drop_t.rarity_curve with
          | None -> []
          | Some _ ->
            List.filter_map
              (fun (_, r, _) ->
                match quality_of r with
                | Some `None ->
                  Some
                    (Printf.sprintf
                       "Drop table %s has a rarity curve but %s has quality None"
                       name
                       (Data.Common_j.string_of_entity_reference r))
                | _ -> None)
              (entries entity)
        in
        let guarantee_errors =
          List.filter_map
            (fun (g : Data.Drop_t.drop_guarantee) ->
              let satisfiable =
                List.exists
                  (fun (kind, r, (gate : Data.Drop_t.drop_gate option)) ->
                    kind = g.kind
                    && (match quality_of r with
                        | Some q -> quality_rank q >= quality_rank g.min_quality
                        | None -> false)
                    &&
                    match gate with
                    | None -> true
                    | Some gate ->
                      Option.is_none gate.monsters
                      &&
                      (match gate.min_rank with
                       | None -> true
                       | Some rank ->
                         monster_rank_order rank <= monster_rank_order g.min_rank
                         || Option.is_some gate.lower_rank_weight))
                  (entries entity)
              in
              if satisfiable
              then None
              else
                Some
                  (Printf.sprintf
                     "Drop table %s guarantees a %s of at least %s for a %s, but no entry can satisfy it"
                     name
                     (Data.Drop_j.string_of_drop_type g.kind)
                     (Data.Quality_j.string_of_quality_type g.min_quality)
                     (Data.Character_j.string_of_monster_rank g.min_rank)))
            (Option.value entity.guarantees ~default:[])
        in
        let chances_errors =
          if
            Option.is_none entity.item_chances
            && (entity.equipment_drops <> [] || entity.weapon_drops <> [])
          then
            [ Printf.sprintf
                "Drop table %s has equipment or weapon entries but no item_chances"
                name
            ]
          else []
        in
        let monster_errors =
          List.concat_map
            (fun (_, r, (gate : Data.Drop_t.drop_gate option)) ->
              match Option.bind gate (fun (g : Data.Drop_t.drop_gate) -> g.monsters) with
              | Some [] ->
                [ Printf.sprintf
                    "Drop table %s lets an empty list of monsters drop %s, so nothing ever drops it: name \
                     the monsters or remove the list"
                    name
                    (Data.Common_j.string_of_entity_reference r)
                ]
              | _ ->
              List.filter_map
                (fun m ->
                  if is_monster m
                  then None
                  else
                    Some
                      (Printf.sprintf
                         "Drop table %s lets only %s drop %s, but that is not a monster"
                         name
                         (Data.Common_j.string_of_entity_reference m)
                         (Data.Common_j.string_of_entity_reference r)))
                (Option.bind gate (fun (g : Data.Drop_t.drop_gate) -> g.monsters)
                 |> Option.value ~default:[]))
            (entries entity)
        in
        curve_errors @ guarantee_errors @ chances_errors @ monster_errors
      | _ -> [])
    definitions
;;

(* Quest tiers: orders are unique, the base tier (lowest order) changes nothing, and the Custom difficulty has a tier
   record *)
let tier_error_messages definitions =
  let tiers =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `QuestDifficulty { key; entity; _ } ->
          Option.map (fun t -> key, t) entity.Data.Quest_t.tier
        | _ -> None)
      definitions
  in
  let order_of (_, (t : Data.Quest_t.quest_tier)) = t.order in
  let duplicate_errors =
    List.filter_map
      (fun ((key, t) as tier) ->
        if List.exists (fun other -> other != tier && order_of other = order_of tier) tiers
        then
          Some
            (Printf.sprintf
               "Quest tier %s has order %d, which another tier has too"
               key
               t.Data.Quest_t.order)
        else None)
      tiers
  in
  let is_identity (t : Data.Quest_t.quest_tier) =
    Option.value t.rate ~default:1. = 1.
    && Option.value t.extra_adds ~default:0. = 0.
    && Option.value t.affixes ~default:[] = []
    && Option.value t.rarity_tilt ~default:0. = 0.
    && Option.value t.gold_multiplier ~default:1. = 1.
  in
  let base_errors =
    match List.sort (fun a b -> compare (order_of a) (order_of b)) tiers with
    | (key, t) :: _ when not (is_identity t) ->
      [ Printf.sprintf
          "Quest tier %s has the lowest order, so it is the base tier and must change nothing"
          key
      ]
    | _ -> []
  in
  let custom_errors =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `QuestDifficulty { key; entity = { difficulty_type = `Custom; tier = None; _ }; _ } ->
          Some
            (Printf.sprintf
               "Quest tier %s is the Custom difficulty and needs a tier record: it is where the knobs start"
               key)
        | _ -> None)
      definitions
  in
  duplicate_errors @ base_errors @ custom_errors @ tiered_quest_spawn_error_messages definitions
;;

(* The most shells fey-rs counts (a u32, tier::Tier::shells) *)
let max_shells = 4294967295

(* Curses (fey-rs #591): orders are unique among curses *)
let curse_error_messages definitions =
  let curses =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Curse { id; key; entity; _ } -> Some (id, key, entity)
        | _ -> None)
      definitions
  in
  let duplicate_errors =
    List.filter_map
      (fun (id, key, (c : Data.Curse_t.curse)) ->
        if List.exists (fun (other, _, (o : Data.Curse_t.curse)) -> other <> id && o.order = c.order) curses
        then Some (Printf.sprintf "Curse %s has order %d, which another curse has too" key c.order)
        else None)
      curses
  in
  (* A shell takes a whole direct hit only as a HitShield status (fey-rs StatusBook::absorb_hit), and every shell a
     monster carries is a stack of its own: the most is each curse naming the status at its highest rank, summed, as
     the run's tier adds them (fey-rs data/rule_status.rs shell_problem says the same at load) *)
  let statuses =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Status { id; entity; _ } -> Some (id, entity)
        | _ -> None)
      definitions
  in
  (* fey-rs counts shells in a u32 (tier::Tier::shells): a rank's count and every status's sum stay within it. A rank
     gives none (absent, or 0 with no status) or a count naming its status (fey-rs rule_status::rank_shells) *)
  let rank_errors =
    List.concat_map
      (fun (_, key, (c : Data.Curse_t.curse)) ->
        List.filter_map
          (fun (r : Data.Curse_t.curse_effect) ->
            let n = Option.value r.shells ~default:0 in
            let problem =
              if n < 0 || n > max_shells
              then Some (Printf.sprintf "a rank's %d shells are out of range: 0 to %d" n max_shells)
              else if n = 0 && Option.is_some r.shell_status
              then Some "a rank with no shells names no shell status"
              else if n > 0 && Option.is_none r.shell_status
              then Some "a rank with shells names its shell status"
              else None
            in
            Option.map (Printf.sprintf "Curse %s: %s" key) problem)
          c.ranks)
      curses
  in
  let most = Hashtbl.create 4 in
  (* every status together (fey-rs tier::Tier::shell_count): one rank of each curse is taken, its highest; summed in
     the lobby's order, the curse whose shells pass the count is named *)
  let all = ref 0 in
  let total_errors = ref [] in
  List.iter
    (fun (_, key, (c : Data.Curse_t.curse)) ->
      let own = Hashtbl.create 4 in
      List.iter
        (fun (r : Data.Curse_t.curse_effect) ->
          match r.shells, r.shell_status with
          | Some n, Some (status : Data.Common_t.entity_reference) when n > 0 && n <= max_shells ->
            let before = Option.value (Hashtbl.find_opt own status.id) ~default:(status, 0) |> snd in
            Hashtbl.replace own status.id (status, max n before)
          | _ -> ())
        c.ranks;
      let highest = Hashtbl.fold (fun _ (_, n) acc -> max n acc) own 0 in
      if !all <= max_shells && !all + highest > max_shells
      then
        total_errors
        := Printf.sprintf "Curse %s: the curses together give more than %d shells" key max_shells :: !total_errors;
      all := !all + highest;
      (* within [all], which counts at least this curse's rank of each status *)
      Hashtbl.iter
        (fun id (status, n) ->
          let before = Option.value (Hashtbl.find_opt most id) ~default:(status, 0) |> snd in
          Hashtbl.replace most id (status, before + n))
        own)
    (List.sort (fun (_, _, (a : Data.Curse_t.curse)) (_, _, (b : Data.Curse_t.curse)) -> compare a.order b.order) curses);
  let shell_errors =
    Hashtbl.fold
      (fun id ((status : Data.Common_t.entity_reference), shells) acc ->
        match List.assoc_opt id statuses with
        | None -> acc (* a missing status is the reference check's *)
        | Some _ when shells > max_shells -> acc (* the total's error says it *)
        | Some (s : Data.Status_t.status) ->
          let problem =
            match s.mechanic with
            | `HitShield _ when Option.is_some s.duration ->
              (* a shell is never renewed: only a hit may spend it *)
              Some "a shell lasts until a hit spends it: no `duration` of its own"
            | `HitShield _ when Option.is_some s.break_burst -> Some "a shell lasts until a hit spends it: no `break_burst`"
            | `HitShield _ ->
              if s.stack.accumulate <> Some true && s.stack.size < shells
              then
                Some
                  (Printf.sprintf
                     "its stack holds %d but a monster carries %d shells: give it a size of %d or more"
                     s.stack.size
                     shells
                     shells)
              else None
            | _ -> Some "a shell takes a whole direct hit: a HitShield status"
          in
          (match problem with
           | Some p -> Printf.sprintf "Curse shell status %s: %s" status.key p :: acc
           | None -> acc))
      most
      []
    |> List.sort compare
  in
  duplicate_errors @ rank_errors @ List.rev !total_errors @ shell_errors
;;

(* The run ending (fey-rs docs/design/runs.md): a board with quests must have a way to finish a run, so at least one
   board quest has [ends_run] and the board can reach it from the start. Reachability follows the rules of the
   board: a quest is offered once the party owns ANY ONE of its required flags ([None] is always owned), and
   clearing a quest grants its flag. A quest that is not on the board (origin other than QuestBoard) is never
   offered, so it cannot be the way out. *)
let run_ending_error_messages definitions =
  let board =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Quest { id; entity; _ } when entity.Data.Quest_t.origin = `QuestBoard ->
          Some (id, entity)
        | _ -> None)
      definitions
  in
  let offered owned (quest : Data.Quest_t.quest) =
    List.exists (fun flag -> flag = `None || List.mem flag owned) quest.required_achievements
  in
  let rec flags_earned owned =
    let grown =
      List.fold_left
        (fun acc (_, (quest : Data.Quest_t.quest)) ->
          if offered owned quest && not (List.mem quest.achievement_on_complete acc)
          then quest.achievement_on_complete :: acc
          else acc)
        owned
        board
    in
    if List.length grown = List.length owned then owned else flags_earned grown
  in
  let reachable = flags_earned [] in
  let endings =
    List.filter (fun (_, (q : Data.Quest_t.quest)) -> q.ends_run = Some true) board
  in
  match board, endings with
  | [], _ -> []
  | _, [] -> [ "Run ending: no quest of the board has ends_run, so a run could never be won" ]
  | _, _ ->
    List.filter_map
      (fun (id, quest) ->
        if offered reachable quest
        then None
        else
          Some
            (Printf.sprintf
               "Run ending: quest %s ends the run but the board never offers it (none of its required achievements can be earned)"
               id))
      endings
;;

(* A parked quest is not in the game (quest.atd [quest_origin]), so nothing a player meets may ask for one: no
   achievement, stage or balance names it. *)
let parked_quest_error_messages definitions =
  let parked =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Quest { id; entity; _ } when entity.Data.Quest_t.origin = `Parked -> Some id
        | _ -> None)
      definitions
  in
  List.concat_map
    (fun definition ->
      let source = Dataset.entity_reference_of_entity_definition definition in
      Dataset.extract_entity_reference_from_entity_definition definition
      |> List.filter_map (fun (target : Data.Common_t.entity_reference) ->
        if List.mem target.id parked
        then Some (Printf.sprintf "Parked quest: %s names %s, which no player can reach" source.id target.id)
        else None))
    definitions
;;

let basic_attack_swing_error_messages definitions =
  let skills =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Skill { id; entity; _ } -> Some (id, entity)
        | _ -> None)
      definitions
  in
  List.filter_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Weapon { key; entity = { basic_attack = Some attack; _ }; _ } ->
        (match List.assoc_opt attack.id skills with
         | Some skill when Data.Validation.basic_attack_missing_swing skill ->
           Some
             (Printf.sprintf
                "Weapon %s: its basic attack %s strikes but has no hit_delay paired with Strike timing"
                key
                attack.key)
         | _ -> None)
      | _ -> None)
    definitions
;;

(* fey-rs #674: every offer of three a player's body is drawn holds a book and a cache, the first plain card drawn
   among its quest's books and the second among its caches. So every plain quest (no oath) of a character's pool
   pays a skill book and a cache (with a weight above zero): the guarantee stands on the data, never on a draw that
   falls back. A sworn quest pays only its armour cache and is drawn as the sworn card. *)
let personal_pool_error_messages definitions =
  let quests =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `PersonalQuest { id; entity; _ } -> Some (id, entity)
        | _ -> None)
      definitions
  in
  let pays (q : Data.Personal_quest_t.personal_quest) wanted =
    List.exists
      (fun (r : Data.Personal_quest_t.personal_reward) ->
        Option.value r.weight ~default:1 > 0 && List.mem r.kind wanted)
      q.rewards
  in
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Character { key; entity = { personal_quests = Some pool; _ }; _ } ->
        List.concat_map
          (fun (reference : Data.Common_t.entity_reference) ->
            match List.assoc_opt reference.id quests with
            | Some (q : Data.Personal_quest_t.personal_quest) when q.oath = None ->
              List.filter_map
                (fun (wanted, name) ->
                  if pays q wanted
                  then None
                  else
                    Some
                      (Printf.sprintf
                         "Character %s: the personal quest %s of its pool pays no %s; every plain quest of a \
                          pool pays a skill book and a cache, so every offer holds both (fey-rs #674)"
                         key
                         reference.key
                         name))
                [ [ `SkillBook ], "skill book"; [ `WeaponCache; `ArmourCache ], "cache" ]
            | _ -> [])
          pool
      | _ -> [])
    definitions
;;

(* A skill that is not a basic attack costs mana, for monsters as for players (#478). A character's skill list holds no
   free skill but its auto attack, a skill a book can teach (a quality above None) is free only when it is a weapon's
   basic attack, and the skill a skill's trigger casts is free only when that owner skill is a basic attack (a weapon's
   or a character's auto attack): a basic attack's follow-up (FollowUpCut, cast by the swords' Slash and Great Sweep)
   is free, a free skill behind a paid skill's trigger is refused. No item or status trigger casts a skill today. *)
let free_skill_error_messages definitions =
  let skills =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Skill { id; key; entity; _ } -> Some (id, (key, entity))
        | _ -> None)
      definitions
  in
  let free id =
    match List.assoc_opt id skills with
    | Some (_, skill) -> skill.Data.Skill_t.cost.mana = 0
    | None -> false
  in
  let weapon_attacks =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Weapon { entity = { basic_attack = Some attack; _ }; _ } -> Some attack.id
        | _ -> None)
      definitions
  in
  let character_errors =
    List.concat_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Character { key; entity; _ } ->
          let basic = Option.map (fun (r : Data.Common_t.entity_reference) -> r.id) entity.auto_attack in
          List.filter_map
            (fun (skill : Data.Common_t.entity_reference) ->
              if free skill.id && basic <> Some skill.id
              then
                Some
                  (Printf.sprintf
                     "Character %s: its skill %s costs no mana; only its basic attack (auto_attack) is free"
                     key
                     skill.key)
              else None)
            entity.skills
        | _ -> [])
      definitions
  in
  let learnable_errors =
    List.filter_map
      (fun (id, (key, (skill : Data.Skill_t.skill))) ->
        if skill.quality <> `None && skill.cost.mana = 0 && not (List.mem id weapon_attacks)
        then
          Some
            (Printf.sprintf
               "Skill %s: a skill book can teach it and it costs no mana; only a weapon's basic attack is free"
               key)
        else None)
      skills
  in
  let basic_attacks =
    weapon_attacks
    @ List.filter_map
        (fun (definition : Data.Entity_t.entity_definition_internal) ->
          match definition with
          | `Character { entity = { auto_attack = Some attack; _ }; _ } -> Some attack.id
          | _ -> None)
        definitions
  in
  let trigger_errors =
    List.concat_map
      (fun (id, (key, (skill : Data.Skill_t.skill))) ->
        if List.mem id basic_attacks
        then []
        else
          List.concat_map
            (fun (trigger : Data.Trigger_t.trigger) ->
              List.filter_map
                (fun (effect : Data.Trigger_t.trigger_effect) ->
                  match effect.skill with
                  | Some cast when free cast.id ->
                    Some
                      (Printf.sprintf
                         "Skill %s: its trigger %s casts %s, which costs no mana; only a basic attack's trigger may cast a free skill"
                         key
                         trigger.key
                         cast.key)
                  | _ -> None)
                trigger.effects)
            (Option.value skill.triggers ~default:[]))
      skills
  in
  character_errors @ learnable_errors @ trigger_errors
;;

(* The name of a JSON enum value, without its quotes *)
let variant_name to_string value =
  let text = to_string value in
  String.sub text 1 (String.length text - 2)
;;

let purpose_name = variant_name Data.Balance_j.string_of_purpose
let slot_name = variant_name Data.Balance_j.string_of_equipment_category
let stat_name = variant_name Data.Balance_j.string_of_stat_type
let event_name = variant_name Data.Balance_j.string_of_trigger_on
let all_purposes : Data.Balance_t.purpose list = [ `Guardian; `Mender; `Striker; `Arcanist ]

(* The armour slots, each of which has one job in the armour rules (#484) *)
let armour_slots : Data.Balance_t.equipment_category list =
  [ `Head; `Shoulders; `Chest; `Back; `Bracers; `Hands; `Legs; `Feet ]
;;

let rec duplicates = function
  | [] -> []
  | x :: rest -> if List.mem x rest then x :: duplicates (List.filter (( <> ) x) rest) else duplicates rest
;;

(* The armour rules of the Global balance entity hold one job per armour slot, one rule per purpose with a primary
   stat, and one size for every line a purpose draws (#484). *)
let armour_rules_error_messages (rules : Data.Balance_t.armour_rules) =
  let job_slots = List.map (fun (job : Data.Balance_t.slot_job) -> job.slot) rules.jobs in
  let slot_errors =
    List.map (fun slot -> Printf.sprintf "Armour rules: the slot %s has two jobs" (slot_name slot)) (duplicates job_slots)
    @ List.filter_map
        (fun slot ->
          if List.mem slot job_slots then None
          else Some (Printf.sprintf "Armour rules: the slot %s has no job" (slot_name slot)))
        armour_slots
  in
  let sized = List.map (fun (line : Data.Balance_t.line_size) -> line.stat) rules.line_sizes in
  let size_errors =
    List.map
      (fun stat -> Printf.sprintf "Armour rules: the stat %s has two sizes in line_sizes" (stat_name stat))
      (duplicates sized)
  in
  let purpose_errors =
    List.filter_map
      (fun purpose ->
        match
          List.length (List.filter (fun (rule : Data.Balance_t.purpose_rule) -> rule.purpose = purpose) rules.purposes)
        with
        | 0 -> Some (Printf.sprintf "Armour rules: the purpose %s has no rule" (purpose_name purpose))
        | 1 -> None
        | _ -> Some (Printf.sprintf "Armour rules: the purpose %s has two rules" (purpose_name purpose)))
      all_purposes
  in
  let rule_errors =
    List.concat_map
      (fun (rule : Data.Balance_t.purpose_rule) ->
        (if rule.primary = []
         then [ Printf.sprintf "Armour rules: the purpose %s has no primary stat" (purpose_name rule.purpose) ]
         else [])
        @ List.filter_map
            (fun stat ->
              if List.mem stat sized
              then None
              else
                Some
                  (Printf.sprintf
                     "Armour rules: the purpose %s draws the line %s, which has no size in line_sizes"
                     (purpose_name rule.purpose)
                     (stat_name stat)))
            rule.lines)
      rules.purposes
  in
  slot_errors @ size_errors @ purpose_errors @ rule_errors
;;

(* An armour piece lists the purposes it can drop as (none twice), its slot has a job in the armour rules, and each of
   its triggers fires on an event every purpose it lists allows (#484). *)
let armour_piece_error_messages (rules : Data.Balance_t.armour_rules) key (piece : Data.Equipment_t.equipment) =
  let purpose_errors =
    if piece.purposes = []
    then [ Printf.sprintf "Equipment %s: it lists no purpose" key ]
    else
      List.map
        (fun purpose -> Printf.sprintf "Equipment %s: it lists the purpose %s twice" key (purpose_name purpose))
        (duplicates piece.purposes)
  in
  let job_errors =
    if List.exists (fun (job : Data.Balance_t.slot_job) -> job.slot = piece.category) rules.jobs
    then []
    else [ Printf.sprintf "Equipment %s: its slot %s has no job in the armour rules" key (slot_name piece.category) ]
  in
  let events purpose =
    match List.find_opt (fun (rule : Data.Balance_t.purpose_rule) -> rule.purpose = purpose) rules.purposes with
    | Some rule -> rule.trigger_events
    | None -> []
  in
  let trigger_errors =
    List.concat_map
      (fun (trigger : Data.Trigger_t.trigger) ->
        List.filter_map
          (fun purpose ->
            if List.mem trigger.on (events purpose)
            then None
            else
              Some
                (Printf.sprintf
                   "Equipment %s: its trigger %s fires on %s, which the purpose %s does not allow"
                   key
                   trigger.key
                   (event_name trigger.on)
                   (purpose_name purpose)))
          piece.purposes)
      (Option.value piece.triggers ~default:[])
  in
  purpose_errors @ job_errors @ trigger_errors
;;

(* An old id in a save must resolve to one piece, with no live definition of its own. *)
let replacement_error_messages definitions =
  let ids = List.map (fun d -> (Dataset.entity_reference_of_entity_definition d).id) definitions in
  let claimed = Hashtbl.create 8 in
  List.filter_map
    (fun (d : Data.Entity_t.entity_definition_internal) ->
      match d with
      | `Equipment { key; entity = { replaces = Some old; _ }; _ } ->
        if List.mem old ids then Some (Printf.sprintf "Equipment %s replaces live id %s" key old)
        else (match Hashtbl.find_opt claimed old with
          | Some first -> Some (Printf.sprintf "Equipment %s and %s both replace %s" first key old)
          | None -> Hashtbl.add claimed old key; None)
      | _ -> None)
    definitions
;;

(* The armour check over a dataset: the rules of the Global balance entity, then every piece against them. No Balance
   entity: nothing to check against. *)
let armour_error_messages definitions =
  match
    List.find_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Balance { entity; _ } -> Some entity.Data.Balance_t.armour
        | _ -> None)
      definitions
  with
  | None -> []
  | Some rules ->
    armour_rules_error_messages rules
    @ List.concat_map
        (fun (definition : Data.Entity_t.entity_definition_internal) ->
          match definition with
          | `Equipment { key; entity; _ } -> armour_piece_error_messages rules key entity
          | _ -> [])
        definitions
;;

(* The delirium quest of the Global balance (#541) is what a swapped pick tells the village quest: its portal effect
   opens onto the quest's own `stage` (required, reference-checked) and its `EnableQuestBoardQuest` starts the quest
   there. So the swap needs the quest to exist (the reference check's) and its own stage to bind it: entering that
   stage then starts no other quest, and a party that lands there lands where the quest plays. *)
let delirium_error_messages definitions =
  let binding_of_stage =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Stage { id; entity; _ } ->
          Some
            ( id,
              Option.map (fun (q : Data.Common_t.entity_reference) -> q.id) entity.quest
            )
        | _ -> None)
      definitions
  in
  let stage_of_quest =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Quest { id; entity; _ } -> Some (id, entity.stage)
        | _ -> None)
      definitions
  in
  List.filter_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Balance { entity; _ } ->
        let quest = entity.Data.Balance_t.delirium.quest in
        (match List.assoc_opt quest.id stage_of_quest with
         | None -> None
         | Some stage when List.assoc_opt stage.id binding_of_stage = Some (Some quest.id)
           -> None
         | Some stage ->
           Some
             (Printf.sprintf
                "Balance delirium quest %s is not bound by its own stage %s (that \
                 stage's quest must name it)"
                quest.key
                stage.key))
      | _ -> None)
    definitions
;;

(* fey-rs#791: the statuses the balance's rules give are ones those rules can give (fey-rs data/rule_status.rs says
   the same at load). The shrine's toll is a share of maximum Health per stack for the rest of the run (the panel says
   that share), the boon a stack for the rest of the run, the broken oath a share of maximum Health (its card says it)
   for the grant's durations; a status death clears or a burst of damage breaks, one with a duration of its own for a run status, or one whose
   stacks take no share, or different ones, would make those words false or the price free *)
let rule_status_problem ~run ~health (s : Data.Status_t.status) =
  if s.keeps_through_death <> Some true
  then Some "it must keep through death (`keeps_through_death`): death would end it"
  else if s.cannot_be_cleansed <> Some true
  then Some "it must resist Purify (`cannot_be_cleansed`) even after a faction change"
  else if (match s.mechanic with `StatChange _ -> false | _ -> true)
  then (* Validation.validate_keeps_through_death; a shield would also be spent by a hit *)
    Some "a status kept through death is a stat change: a StatChange status"
  else if Option.is_some s.break_burst
  then Some "it ends only as its rule says: no `break_burst` (damage to its bearer, who gave it, would break it)"
  else if run && Option.is_some s.duration
  then Some "it lasts the run: it has no `duration` of its own"
  else if not health
  then None
  else if s.stack.accumulate = Some true
  then Some "its stacks are capped (no `accumulate`): more would take all of maximum Health"
  else (
    match s.mechanic with
    | `StatChange { stat = `HealthModifier; _ } ->
      (match Option.value s.stack.magnitudes ~default:[] with
       | [] -> Some "its stack names its magnitude (`stack.magnitudes`): an application carries none"
       | first :: rest when List.exists (fun m -> m <> first) rest ->
         Some "every stack takes the same share (`stack.magnitudes` all equal)"
       | first :: _ when not (first > -1. && first < 0.) ->
         Some (Printf.sprintf "its magnitude %g is not a share of maximum Health lost (between -1 and 0)" first)
       | first :: _ when first *. float_of_int s.stack.size <= -1. ->
         (* every stack up to the cap takes some Health, or the last would be paid for nothing *)
         Some
           (Printf.sprintf
              "its %d stacks of %g together take all of maximum Health: keep their sum above -1"
              s.stack.size
              first)
       | _ -> None)
    | _ -> Some "it takes maximum Health: a StatChange of HealthModifier")
;;

(* fey-rs#803: an Elite buff lasts exactly as long as the body that carries it (fey-rs data/rule_status.rs elite_problem
   says the same at load), and it is what a hit of the Elite does *)
let elite_buff_problem (s : Data.Status_t.status) =
  if s.cannot_be_cleansed <> Some true
  then Some "it must resist a dispel (`cannot_be_cleansed`)"
  else if s.keeps_through_death = Some true
  then Some "it ends with the body: no `keeps_through_death`"
  else if Option.is_some s.duration || Option.is_some s.break_burst
  then Some "it lasts as long as the body: no `duration` and no `break_burst`"
  else if (match s.mechanic with `StatChange _ -> false | _ -> true)
  then Some "nothing spends it or ticks: a StatChange status"
  else if Option.value s.triggers ~default:[] = []
  then Some "it says what a hit of the Elite does: it has triggers"
  else None
;;

let rule_status_error_messages definitions =
  let statuses =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Status { id; entity; _ } -> Some (id, entity)
        | _ -> None)
      definitions
  in
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Balance { entity; _ } ->
        let shrine = entity.Data.Balance_t.delirium.shrine in
        List.filter_map
          (fun (name, (r : Data.Common_t.entity_reference), run, health) ->
            (* a missing status is the reference check's *)
            Option.bind (List.assoc_opt r.id statuses) (rule_status_problem ~run ~health)
            |> Option.map (Printf.sprintf "Balance %s status %s: %s" name r.key))
          [ "shrine toll", shrine.toll, true, true;
            "shrine boon", shrine.boon, true, false;
            "broken oath", entity.personal.oath_broken.status, false, true
          ]
        @ List.filter_map
            (fun (r : Data.Common_t.entity_reference) ->
              Option.bind (List.assoc_opt r.id statuses) elite_buff_problem
              |> Option.map (Printf.sprintf "Balance elite buff status %s: %s" r.key))
            entity.elite.buffs
      | _ -> [])
    definitions
;;

(* A passive a weapon can roll is one of the balance's (fey-rs#901): a key is a plain string, so no reference check sees it. *)
let weapon_passive_error_messages definitions =
  let known =
    List.concat_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Balance { entity; _ } ->
          List.map (fun (p : Data.Balance_t.passive) -> p.key) entity.Data.Balance_t.passives
        | _ -> [])
      definitions
  in
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Weapon { key; entity; _ } ->
        Option.value entity.Data.Weapon_t.passives ~default:[]
        |> List.filter (fun passive -> not (List.mem passive known))
        |> List.map (fun passive ->
             Printf.sprintf "Weapon %s: its passive %s is none of the balance's passives" key passive)
      | _ -> [])
    definitions
;;

(* A marked launch must itself supply a drawable path or landing circle. *)
let preview_projectile_error_messages definitions =
  let projectiles =
    List.filter_map
      (function
        | `Projectile (p : Data.Entity_t.projectile_entity_definition) -> Some (p.id, p.entity)
        | _ -> None)
      definitions
  in
  List.concat_map
    (function
      | `Skill (s : Data.Entity_t.skill_entity_definition) ->
        Data.Validation.presentation_sources s.entity.execution_root.child
        |> List.filter_map (function
          | `Preview, `Projectile (n : Data.Skill_t.skill_action_projectile_node) ->
            (match List.assoc_opt n.projectile.id projectiles, s.entity.channel with
             | Some (`Straight _ | `Arc _), None | Some (`Beam _ | `Closing _), Some _ -> None
             | None, _ -> None (* reference check *)
             | _ -> Some (Printf.sprintf "Skill %s: incompatible Preview projectile %s" s.key n.projectile.key))
          | _ -> None)
      | _ -> [])
    definitions
;;

(* A ring flies along lines marked from the cast on, and a body takes one shot of it: only a Straight shot has such
   a line, and a pair shock would count the bodies the other shots of the ring hit *)
let ring_projectile_error_messages definitions =
  let projectiles =
    List.filter_map
      (function
        | `Projectile (p : Data.Entity_t.projectile_entity_definition) -> Some (p.id, p.entity)
        | _ -> None)
      definitions
  in
  List.concat_map
    (function
      | `Skill (s : Data.Entity_t.skill_entity_definition) ->
        Data.Validation.ring_projectiles (`Requirement s.entity.execution_root)
        |> List.filter_map (fun (reference : Data.Common_t.entity_reference) ->
          match List.assoc_opt reference.id projectiles with
          | None (* reference check *) | Some (`Straight { pair_shock = None; _ }) -> None
          | Some _ ->
            Some
              (Printf.sprintf
                 "Skill %s: a ring launches Straight projectiles without a pair shock, %s is not one"
                 s.key reference.key))
      | _ -> [])
    definitions
;;

(* A scattered shot lands on the place chosen for it: only an Arc lands on a place, and it must reach the farthest one *)
let scatter_projectile_error_messages definitions =
  let projectiles =
    List.filter_map
      (function
        | `Projectile (p : Data.Entity_t.projectile_entity_definition) -> Some (p.id, p.entity)
        | _ -> None)
      definitions
  in
  List.concat_map
    (function
      | `Skill (s : Data.Entity_t.skill_entity_definition) ->
        Data.Validation.scattered_projectiles (`Requirement s.entity.execution_root)
        |> List.filter_map (fun ((reference : Data.Common_t.entity_reference), spread) ->
          match List.assoc_opt reference.id projectiles with
          | None (* reference check *) -> None
          | Some (`Arc (a : Data.Projectile_t.projectile_arc)) when a.max_range >= spread -> None
          | Some _ ->
            Some
              (Printf.sprintf
                 "Skill %s: a scatter over %g units launches Arc projectiles that reach as far, %s is not one"
                 s.key spread reference.key))
      | _ -> [])
    definitions
;;

(* A channelled skill pulses through exactly one Beam or Closing projectile, and its cast distance is that beam's range or
   where that ring starts (the client draws from it, so the two numbers must agree). Both are pulsed only by a channel,
   so one no channelled skill uses would pulse on nothing. A ring draws in over the channel's duration, and only a beam
   turns *)
let channel_error_messages definitions =
  let beams =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Projectile { id; entity = `Beam b; _ } -> Some (id, (b.range, false))
        | `Projectile { id; entity = `Closing c; _ } -> Some (id, (c.from, true))
        | _ -> None)
      definitions
  in
  let channelled_beams =
    List.concat_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Skill { entity = { channel = Some _; _ } as skill; _ } ->
          List.map
            (fun (reference : Data.Common_t.entity_reference) -> reference.id)
            (Data.Validation.projectile_nodes (`Requirement skill.execution_root))
        | _ -> [])
      definitions
  in
  let unused_beams =
    List.filter_map
      (fun (id, _) ->
        if List.mem id channelled_beams
        then None
        else Some (Printf.sprintf "Projectile %s: a Beam or a Closing ring is pulsed only by a channelled skill and none uses it" id))
      beams
  in
  unused_beams
  @ List.filter_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Skill { key; entity = { channel = Some _; _ } as skill; _ } ->
        (match Data.Validation.projectile_nodes (`Requirement skill.execution_root) with
         | [ reference ] ->
           (match List.assoc_opt reference.id beams with
            | Some (_, true)
              when Option.fold ~none:true ~some:(fun (c : Data.Skill_t.skill_channel) ->
                     Option.is_none c.duration || c.turns = Some true)
                     skill.channel ->
              Some (Printf.sprintf "Skill %s: a Closing ring needs a duration to draw in over and never turns" key)
            | Some (reach, _) when reach = skill.cast_distance.max -> None
            | Some (reach, _) ->
              Some
                (Printf.sprintf
                   "Skill %s: its cast distance %g is not the range %g of its beam"
                   key skill.cast_distance.max reach)
            | None -> Some (Printf.sprintf "Skill %s: a channel pulses through a Beam or Closing projectile, %s is not one" key reference.key))
         | _ -> Some (Printf.sprintf "Skill %s: a channel needs exactly one Projectile node (its beam)" key))
       | _ -> None)
      definitions
  ;;

(* Only direct hits run in a trigger cast. A status-only cast needs no damage figure. *)
let card_combo_error_messages definitions =
  let skills, statuses =
    List.fold_left
      (fun (skills, statuses) (def : Data.Entity_t.entity_definition_internal) ->
        match def with
        | `Skill { id; key; entity; _ } ->
          let hits = Data.Validation.hit_nodes entity.execution_root.child in
          let summaries =
            List.filter (fun (n : Data.Skill_t.skill_action_hit_effect_node) -> n.combo_summary = Some true) hits
          in
          (id, (key, entity, hits, summaries)) :: skills, statuses
        | `Status s -> skills, s.id :: statuses
        | _ -> skills, statuses)
      ([], []) definitions
  in
  let check key (t : Data.Trigger_t.trigger) (e : Data.Trigger_t.trigger_effect) =
    let error reason = Some (Printf.sprintf "Skill %s trigger %s: card_combo %s" key t.key reason) in
    if e.card_combo <> Some true then None
    else
      match t.on, t.status, t.min_stacks, e.skill with
      | `StatusApplied, Some marker, Some stacks, Some cast when stacks > 0 && List.mem marker.id statuses ->
        (match List.assoc_opt cast.id skills with
         | None -> error "needs a resolved skill"
         | Some (_, _, _ :: _, []) -> error ("needs a combo_summary Hit in " ^ cast.key)
         | Some _ -> None)
      | _ -> error "needs a skill cast, a resolved StatusApplied marker and positive min_stacks"
  in
  List.concat_map
    (fun (_, (key, (skill : Data.Skill_t.skill), _, summaries)) ->
      let duplicates =
        match summaries with
        | _ :: _ :: _ -> [ Printf.sprintf "Skill %s: multiple combo_summary Hits" key ]
        | _ -> []
      in
      duplicates
      @ List.concat_map
          (fun (t : Data.Trigger_t.trigger) -> List.filter_map (check key t) t.effects)
          (Option.value skill.triggers ~default:[]))
    skills
;;

(* A Cleanse node takes harm off allies or the caster (#49): one aimed at enemies is refused *)
let cleanse_error_messages definitions =
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Skill { key; entity = skill; _ } ->
        List.filter_map
          (fun (n : Data.Skill_t.skill_action_cleanse_node) ->
            if Data.Validation.cleanse_aims_at_allies n
            then None
            else
              Some
                (Printf.sprintf
                   "Skill %s: Cleanse node %s aims at enemies; a cleanse takes harm off allies or the caster \
                    (target Ally, or a Self mechanic)"
                   key n.name))
          (Data.Validation.cleanse_nodes (`Requirement skill.execution_root))
      | _ -> [])
    definitions
;;

(* A creature's attack voice belongs to the creature (fey-rs#121): a skill says it with an `AttackVoice` node,
   never by the key of a sound that some character names as its `attack_sound` *)
let attack_voice_error_messages definitions =
  let voices =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Character { entity; _ } ->
          Option.map (fun (r : Data.Common_t.entity_reference) -> r.id) entity.attack_sound
        | _ -> None)
      definitions
  in
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Skill { key; entity = skill; _ } ->
        Dataset.extract_entity_reference_from_skill_entity skill
        @ Dataset.extract_entity_reference_from_triggers skill.triggers
        |> List.filter_map (fun (r : Data.Common_t.entity_reference) ->
          if List.mem r.id voices
          then
            Some
              (Printf.sprintf
                 "Skill %s: names the creature voice %s by key; use an AttackVoice node, which says the caster's own"
                 key r.key)
          else None)
      | _ -> [])
    definitions
;;

(* The screens show these texts as written (#450, #457), so the validation owns how long each may be: the
   limit of the place that shows it, counted in characters (not bytes). One limit per text, named once. *)
let skill_description_max = 200 (* the skill card *)
let status_description_max = 160 (* a status inside an item's effect line *)
let quest_description_max = 220 (* the six lines of the board card *)
let objective_title_max = 120 (* the board card and the accepted banner *)
let quest_message_max = 160 (* the foot of the quest tracker *)

let char_count text =
  String.fold_left
    (fun count c -> if Char.code c land 0xC0 = 0x80 then count else count + 1)
    0
    text
;;

(* [entity]: [text] is N characters, [screen] shows at most [max] *)
let text_too_long ~entity ~text ~screen ~max value =
  let length = char_count value in
  if length > max
  then Some (Printf.sprintf "%s: %s is %d characters, %s shows at most %d" entity text length screen max)
  else None
;;

(* The objective titles and the Message texts of a quest tree, with what each is *)
let rec quest_texts (node : Data.Quest_t.quest_node_internal) =
  match node with
  | `Sequence { children; _ } | `Parallel { children; _ } -> List.concat_map quest_texts children
  | `Protect { child; _ } -> quest_texts child
  | `Objective { name; metadata; _ } -> [ `Objective_title (name, metadata.Data.Common_t.title) ]
  | `Action { name; action = `Message { message; _ }; _ } -> [ `Message (name, message) ]
  | `Action _ | `Wait _ -> []
;;

let text_length_error_messages definitions =
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Skill { key; entity; _ } ->
        [ text_too_long ~entity:("Skill " ^ key) ~text:"its description" ~screen:"the card"
            ~max:skill_description_max entity.metadata.description ]
      | `Status { key; entity; _ } ->
        [ text_too_long ~entity:("Status " ^ key) ~text:"its description" ~screen:"an item's effect line"
            ~max:status_description_max entity.metadata.description ]
      | `Quest { key; entity; _ } ->
        let entity_name = "Quest " ^ key in
        text_too_long ~entity:entity_name ~text:"its description" ~screen:"the board card"
          ~max:quest_description_max entity.metadata.description
        :: List.map
             (function
               | `Objective_title (name, title) ->
                 text_too_long ~entity:entity_name ~text:("the title of objective " ^ name)
                   ~screen:"the board card" ~max:objective_title_max title
               | `Message (name, message) ->
                 text_too_long ~entity:entity_name ~text:("the message of action " ^ name)
                   ~screen:"the quest tracker" ~max:quest_message_max message)
             (quest_texts entity.root)
      | _ -> [])
    definitions
  |> List.filter_map Fun.id
;;

(* The smallest change of a stat that its display rule shows: one unit of the last displayed decimal, taken
   back to the stored unit (format, scale and decimals of the rule). Read by every check that a number must
   show on the card (#453) *)
let smallest_change_shown (display : Data.Stat_t.stat_display) =
  let to_shown =
    Option.value display.scale ~default:1.0
    *. (match display.format with
        | `Flat -> 1.0
        | `Percent | `Change -> 100.0)
  in
  10. ** float_of_int (-display.decimals) /. to_shown
;;

let stat_type_name stat_type =
  Base.String.strip ~drop:(fun c -> c = '"') (Data.Stat_j.string_of_stat_type stat_type)
;;

(* A stat's conversion is a visible change on the card: [per_point] is at least the smallest change that the
   display rule shows. A gain the card cannot show cannot be in the table (#453) *)
let conversion_error_messages definitions =
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Stat { key; entity = { conversions = Some conversions; display; _ }; _ } ->
        let step = smallest_change_shown display in
        List.filter_map
          (fun ({ attribute; per_point } : Data.Stat_t.stat_conversion) ->
            if Float.abs per_point >= step *. (1. -. 1e-9)
            then None
            else
              Some
                (Printf.sprintf
                   "Stat %s: %s gives too little to show: %g per point reads as a change of less than the %g that %d decimals show"
                   key
                   (stat_type_name attribute)
                   per_point
                   step
                   display.decimals))
          conversions
      | _ -> [])
    definitions
;;

(* The stats of a sheet read by the sheet's fields, the attributes (whole numbers) left out *)
let sheet_stats (sheet : Data.Stat_t.stat_sheet) : (Data.Stat_t.stat_type * float) list =
  [ `Armor, sheet.armor;
    `MagicResist, sheet.magic_resist;
    `Health, sheet.health;
    `Mana, sheet.mana;
    `DamageTakenModifier, sheet.damage_taken_modifier;
    `DamageModifier, sheet.damage_modifier;
    `MovementSpeed, sheet.movement_speed;
    `MovementSpeedModifier, sheet.movement_speed_modifier;
    `AttackSpeed, sheet.attack_speed;
    `AttackPower, sheet.attack_power;
    `AbilityPower, sheet.ability_power;
    `CriticalChance, sheet.critical_chance;
    `CriticalDamage, sheet.critical_damage;
    `CooldownReduction, sheet.cooldown_reduction;
    `DodgeChance, sheet.dodge_chance;
    `ManaRegen, sheet.mana_regen;
    `HealthRegen, sheet.health_regen;
    `ExperienceModifier, sheet.experience_modifier;
    `GoldModifier, sheet.gold_modifier;
    `LifeSteal, sheet.life_steal;
    `HealthModifier, sheet.health_modifier;
    `BlockChance, Option.value sheet.block_chance ~default:0.
  ]
;;

(* Every character's sheet is what its stats' displays write as it is: each base value is a whole number of the
   smallest change its stat's display shows (players #453, every character since fey-rs #473) *)
let character_sheet_error_messages definitions =
  let displays =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Stat { entity = { stat_type; display; _ }; _ } -> Some (stat_type, display)
        | _ -> None)
      definitions
  in
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Character { key; entity = { stat_sheet; _ }; _ } ->
        List.filter_map
          (fun (stat_type, value) ->
            match List.assoc_opt stat_type displays with
            | None -> None
            | Some display ->
              let step = smallest_change_shown display in
              let steps = value /. step in
              if Float.abs (steps -. Float.round steps) < 1e-6
              then None
              else
                Some
                  (Printf.sprintf
                     "Character %s: base %s %g does not show as it is in steps of %g; the nearest values that show are %g and %g"
                     key
                     (stat_type_name stat_type)
                     value
                     step
                     (Float.floor steps *. step)
                     (Float.ceil steps *. step)))
          (sheet_stats stat_sheet)
      | _ -> [])
    definitions
;;

(* A rota casts what the character knows: each of its skills is on the character's list (fey-rs #896) *)
let rota_error_messages definitions =
  List.concat_map
    (function
      | `Character ({ key; entity; _ } : Data.Entity_t.character_entity_definition) ->
        Option.value ~default:[] entity.rota
        |> List.concat_map (fun (p : Data.Character_t.rota_phase) -> p.opening @ p.cycle)
        |> List.filter_map (fun (step : Data.Character_t.rota_step) ->
          if List.mem step.skill entity.skills
          then None
          else Some (Printf.sprintf "Character %s: its rota casts %s, which is not on its skills" key step.skill.key))
        |> List.sort_uniq compare
      | _ -> [])
    definitions
;;

(* A part of a division (fey-rs #1064) is a piece of another's fight: its kill pays nothing, and it does not divide or
   sit still for a nest *)
let division_error_messages definitions =
  let entity_of (reference : Data.Common_t.entity_reference) =
    List.find_map
      (function
        | `Character ({ id; entity; _ } : Data.Entity_t.character_entity_definition) when id = reference.id -> Some entity
        | _ -> None)
      definitions
  in
  List.concat_map
    (function
      | `Character ({ key; entity = { division = Some { parts; _ }; _ }; _ } : Data.Entity_t.character_entity_definition) ->
        List.concat_map
          (fun ({ character; _ } : Data.Character_t.division_part) ->
            match entity_of character with
            | None -> []
            | Some part ->
              let problem bad text =
                if bad then [ Printf.sprintf "Character %s: its part %s %s" key character.key text ] else []
              in
              problem (part.kill_xp_share <> Some 0.) "pays for its kill (kill_xp_share must be 0)"
              @ problem (Option.is_some part.division) "divides itself"
              @ problem (Option.is_some part.nest) "is a nest")
          parts
      | _ -> [])
    definitions
;;

(* What never attacks names no auto attack, everything else names one: a structure (the barn doors), an animal
   (skittish) and a character an Escort names (it gets the traveller brain, which never casts, fey-rs #479) have
   none, a monster or a hero without one is a data error (fey-rs #444) *)
let auto_attack_error_messages definitions =
  let escorted = List.map snd (escorted_characters definitions) in
  List.filter_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Character { key; entity; _ } as definition ->
        let never_attacks =
          entity.Data.Character_t.structure = Some true
          || Option.is_some entity.skittish
          || List.mem (Dataset.entity_reference_of_entity_definition definition) escorted
        in
        (match never_attacks, entity.auto_attack with
         | true, Some attack ->
           Some
             (Printf.sprintf
                "Character %s: a structure, an animal or an escorted character never attacks, so it names no auto attack (it names %s)"
                key
                attack.key)
         | false, None ->
           Some
             (Printf.sprintf
                "Character %s: names no auto attack; only a structure, an animal (skittish) or a character an Escort names goes without one"
                key)
         | true, None | false, Some _ -> None)
      | _ -> None)
    definitions
;;

(* A character's starting kit (starting_equipment, then starting_weapons) is all worn at once, by the rules of
   fey_core's [Inventory::equip]: one piece per equipment category; one weapon in each hand, a two-hander taking
   both; an off-hand weapon only of a category the main-hand weapon names in its off_hands. A non-player character
   wears its kit with nothing in a bag, so a piece left over would sit unequipped (fey-rs #479) *)
let kit_wear_error_messages definitions =
  let find reference =
    List.find_opt
      (fun definition -> Dataset.entity_reference_of_entity_definition definition = reference)
      definitions
  in
  let equipment =
    List.filter_map (fun reference ->
      match find reference with
      | Some (`Equipment { entity; _ }) -> Some (reference.Data.Common_t.key, entity.Data.Equipment_t.category)
      | _ -> None)
  in
  let weapons =
    List.filter_map (fun reference ->
      match find reference with
      | Some (`Weapon { entity; _ }) -> Some (reference.Data.Common_t.key, entity.Data.Weapon_t.hand, entity)
      | _ -> None)
  in
  let rec duplicate_categories = function
    | [] -> []
    | (key, category) :: rest ->
      (match List.find_opt (fun (_, c) -> c = category) rest with
       | Some (other, _) -> [ key, other ]
       | None -> [])
      @ duplicate_categories rest
  in
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Character { key; entity; _ } ->
        let pieces = equipment (Option.value entity.Data.Character_t.starting_equipment ~default:[]) in
        let held = weapons (Option.value entity.starting_weapons ~default:[]) in
        let in_hand hands = List.filter (fun (_, hand, _) -> List.mem hand hands) held in
        let mains = in_hand [ `MainHand; `TwoHand ]
        and offs = in_hand [ `OffHand; `TwoHand ] in
        let names l = String.concat ", " (List.map (fun (k, _, _) -> k) l) in
        List.map
          (fun (a, b) ->
            Printf.sprintf "Character %s: starting equipment %s and %s take the same slot" key a b)
          (duplicate_categories pieces)
        @ (if List.length mains > 1
           then [ Printf.sprintf "Character %s: starting weapons %s cannot all be in the main hand" key (names mains) ]
           else [])
        @ (if List.length offs > 1
           then [ Printf.sprintf "Character %s: starting weapons %s cannot all be in the off hand" key (names offs) ]
           else [])
        @ (match mains, offs with
        | [ (main, `MainHand, main_entity) ], [ (off, `OffHand, off_entity) ]
          when not (List.mem off_entity.Data.Weapon_t.category main_entity.Data.Weapon_t.off_hands) ->
          [ Printf.sprintf
              "Character %s: starting weapon %s does not allow %s in the off hand (its off_hands)"
              key
              main
              off ]
           | _ -> [])
      | _ -> [])
    definitions
;;

(* The radius of a character's body, as the game's movement gives it (fey-rs `character_radius`): its stated
   [body_radius], else the constant of its type times the x scale of its variant *)
let character_radius (c : Data.Character_t.character) =
  match c.body_radius with
  | Some radius -> radius
  | None ->
    let base =
      match c.character_type with
      | `Adventurer -> Shared.radius_adventurer
      | `Slime -> Shared.radius_slime
      | `Boar -> Shared.radius_boar
      | `Beast -> Shared.radius_beast
    in
    base
    *. Option.fold
         ~none:1.0
         ~some:(fun (v : Data.Character_t.character_variant) -> v.scale.x)
         c.variant
;;

(* A carried prop's body has at most [Data.Validation.max_carried_bodies] discs, and none may overlap its walker's
   (fey-rs #589): each centre stands at least the two radii from his, or the stage would push him off his own cart
   every tick *)
let carried_body_error_messages definitions =
  List.concat_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Character { key; entity = { carried_prop = Some { bodies = Some bodies; _ }; _ } as c; _ } ->
        let walker = character_radius c in
        let count = List.length bodies in
        (if count > Data.Validation.max_carried_bodies
         then
           [ Printf.sprintf
               "Character %s: the carried prop's body has %d discs, at most %d (each is a collider every tick)"
               key
               count
               Data.Validation.max_carried_bodies
           ]
         else [])
        @ List.filter_map
          (fun (b : Data.Character_t.carried_body) ->
            let distance = Float.hypot b.x b.z in
            if distance +. 1e-9 >= walker +. b.radius (* touching passes: 0.4 +. 0.55 is a hair above 0.95 *)
            then None
            else
              Some
                (Printf.sprintf
                   "Character %s: a disc of the carried prop's body (radius %g at %g from the centre) overlaps the \
                    character's own body (radius %g); it needs %g"
                   key
                   b.radius
                   distance
                   walker
                   (walker +. b.radius)))
          bodies
      | _ -> [])
    definitions
;;

(* The scale of an anchor's transform is the size its model is drawn at, and its foot with it (fey-rs#675): on an
   anchor that draws a model it is uniform and above 0. The game draws a post (a lamp, a shrine, the board, the
   merchant's cart) at it; a chest, a lever or a zone stands at its pack's size, so its scale stays 1. A portal or a
   spawn point draws no model and its scale is not read *)
let anchor_scale_error_messages definitions =
  List.filter_map
    (fun (definition : Data.Entity_t.entity_definition_internal) ->
      match definition with
      | `Anchor { key; entity; _ } ->
        let (s : Data.Common_t.vector3) = (anchor_transform entity).scale in
        let uniform = s.x = s.y && s.y = s.z in
        (match entity with
         | `Portal _ | `SpawnPoint _ -> None
         | `Chest _ | `Lever _ | `Zone _ when not (uniform && s.x = 1.) ->
           Some (Printf.sprintf "Anchor %s: a chest, a lever or a zone stands at its pack's size; its scale is 1" key)
         | _ when not (uniform && s.x > 0.) ->
           Some (Printf.sprintf "Anchor %s: the scale its model is drawn at is uniform and above 0" key)
         | _ -> None)
      | _ -> None)
    definitions
;;

(* Map generation (docs/design/mapgen.md): a stage with a generator spec must be generatable. The spec is
   feasible (the static checks of the Rust generator), every anchor of the stage is bound to a generated slot
   with contiguous ordinals, and every quest played on the stage finds its anchors and its rooms in the spec.
   Room prefab ids are unique and their slots lie inside the room. *)
let generator_error_messages definitions =
  let ref_string (r : Data.Common_t.entity_reference) = r.id in
  let prefabs = room_prefabs definitions in
  let anchors =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Anchor { entity; _ } ->
          let binding = anchor_binding_of entity in
          Some (Dataset.entity_reference_of_entity_definition definition, binding)
        | _ -> None)
      definitions
  in
  let anchor_entities =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Anchor { entity; _ } -> Some ((Dataset.entity_reference_of_entity_definition definition).id, entity)
        | _ -> None)
      definitions
  in
  let template_anchors =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Anchor { entity = `LampPost _ | `HealingShrine _ | `SacrificeShrine _ | `SpawnPoint _ | `Lever _; _ } ->
          Some (Dataset.entity_reference_of_entity_definition definition).id
        | _ -> None)
      definitions
  in
  let prefab = prefab_slots prefabs in
  let character_defs =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Character { entity; _ } ->
          Some ((Dataset.entity_reference_of_entity_definition definition).id, entity)
        | _ -> None)
      definitions
  in
  let rec spawned_by_node (node : Data.Quest_t.quest_node_internal) =
    match node with
    | `Sequence n -> List.concat_map spawned_by_node n.children
    | `Parallel n -> List.concat_map spawned_by_node n.children
    | `Protect n -> n.character.id :: spawned_by_node n.child
    | `Wait _ -> []
    | `Objective n ->
      (match n.condition with
       | `Channel c -> List.map (fun (s : Data.Spawn_t.spawn) -> s.character.id) c.spawns
       | _ -> [])
    | `Action n ->
      (match n.action with
       | `Spawn a -> [ a.spawn.character.id ]
       | `StartEscalation a -> [ a.spawn.id ]
       | `StartDrains a -> [ a.spawn.id ]
       | `SpawnAtRemains a -> [ a.character.id; a.remains_of.id ]
       | `Rehome a -> [ a.character.id ]
       | _ -> [])
  in
  let prefab_errors =
    List.concat_map
      (fun (reference, (p : Data.Room_prefab_t.room_prefab)) ->
        let name = ref_string reference in
        let duplicate =
          if List.exists
               (fun (other, (o : Data.Room_prefab_t.room_prefab)) ->
                 other <> reference && o.prefab_id = p.prefab_id)
               prefabs
          then [ Printf.sprintf "Room prefab %s: prefab_id %s is used by another prefab" name p.prefab_id ]
          else []
        in
        let hx = p.size.x /. 2. and hz = p.size.z /. 2. in
        let outside =
          List.filter_map
            (fun (s : Data.Room_prefab_t.prefab_slot) ->
              if Float.abs s.x <= hx && Float.abs s.z <= hz
              then None
              else
                Some
                  (Printf.sprintf
                     "Room prefab %s: slot at (%g, %g) is outside the %g x %g room"
                     name
                     s.x
                     s.z
                     p.size.x
                     p.size.z))
            p.slots
        in
        let size =
          if p.size.x > 0. && p.size.z > 0.
          then []
          else [ Printf.sprintf "Room prefab %s: size must be positive" name ]
        in
        duplicate @ outside @ size)
      prefabs
  in
  let stage_errors =
    List.concat_map
      (fun (definition : Data.Entity_t.entity_definition_internal) ->
        match definition with
        | `Stage { entity = { generator = Some spec; anchors = stage_anchors; _ }; _ } ->
          let stage_reference = Dataset.entity_reference_of_entity_definition definition in
          let stage_name = ref_string stage_reference in
          let spec_errors =
            List.map
              (fun m -> Printf.sprintf "Stage %s generator: %s" stage_name m)
              (Mapgen_check.spec_problems ~prefab spec)
          in
          let class_errors =
            match spec.corridor_body_class with
            | None -> []
            | Some admitted ->
              let quest_characters =
                definitions
                |> List.filter_map (fun (d : Data.Entity_t.entity_definition_internal) ->
                     match d with
                     | `Quest { entity; _ } when entity.stage.id = stage_name ->
                       Some (spawned_by_node entity.root)
                     | _ -> None)
                |> List.concat
              in
              let adventurers =
                character_defs
                |> List.filter_map (fun (id, (c : Data.Character_t.character)) ->
                     if c.character_type = `Adventurer then Some id else None)
              in
              (* Structures do not move, so corridors never have to let them through. *)
              List.sort_uniq String.compare (quest_characters @ adventurers)
              |> List.filter_map (fun id ->
                   match List.assoc_opt id character_defs with
                   | Some character
                     when character.structure <> Some true && character_radius character > admitted ->
                     Some
                       (Printf.sprintf
                          "Stage %s corridor body class %g does not admit character %s (radius %g)"
                          stage_name
                          admitted
                          id
                          (character_radius character))
                   | _ -> None)
          in
          let bindings =
            List.filter_map
              (fun (a : Data.Common_t.entity_reference) ->
                match List.assoc_opt a anchors with
                | Some (Some binding) -> Some (a.id, binding)
                | _ -> None)
              stage_anchors
          in
          let unbound_errors =
            List.filter_map
              (fun (a : Data.Common_t.entity_reference) ->
                match List.assoc_opt a anchors with
                | Some None ->
                  Some
                    (Printf.sprintf
                       "Stage %s has a generator, so anchor %s needs a binding"
                       stage_name
                       (ref_string a))
                | _ -> None)
              stage_anchors
          in
          let every (b : Data.Generator_t.anchor_binding) = b.every = Some true in
          let every_errors =
            List.filter_map
              (fun (id, (b : Data.Generator_t.anchor_binding)) ->
                if not (every b)
                then
                  if b.min_count <> None
                  then
                    Some
                      (Printf.sprintf
                         "Stage %s: anchor %s has a min_count, which only an anchor bound with every may have"
                         stage_name
                         id)
                  else None
                else if not (List.mem id template_anchors)
                then
                  Some
                    (Printf.sprintf
                       "Stage %s: anchor %s is bound with every, which only a LampPost, a HealingShrine, a SacrificeShrine, a SpawnPoint or a Lever may be"
                       stage_name
                       id)
                else if b.ordinal <> None
                then
                  Some
                    (Printf.sprintf
                       "Stage %s: anchor %s is bound with every, so it has no ordinal"
                       stage_name
                       id)
                else None)
              bindings
          in
          let gate_errors =
            let bound slot =
              List.filter_map
                (fun (id, (b : Data.Generator_t.anchor_binding)) ->
                  if b.slot = slot then Some (id, b) else None)
                bindings
            in
            let needs slot =
              Printf.sprintf
                "Stage %s places gates, so it needs an anchor bound to the %s slot"
                stage_name
                slot
            in
            match spec.gates with
            | None -> []
            | Some g ->
              let levers = bound `Lever in
              (if levers = [] then [ needs "Lever" ] else [])
              @ List.filter_map
                  (fun (id, b) ->
                    if every b
                    then None
                    else
                      Some
                        (Printf.sprintf
                           "Stage %s: lever anchor %s must be bound with every (one per gate)"
                           stage_name
                           id))
                  levers
              @
              (match g.locked with
               | None -> []
               | Some { wake } ->
                 let packs = List.map fst (bound `GatePack) in
                 (if packs = [] then [ needs "GatePack" ] else [])
                 @ List.filter_map
                     (fun (s : Data.Spawn_t.spawn) ->
                       if List.mem s.anchor.id packs
                       then None
                       else
                         Some
                           (Printf.sprintf
                              "Stage %s: a wake spawn names anchor %s, which is not bound to the GatePack slot"
                              stage_name
                              s.anchor.id))
                     wake)
          in
          (* the guards of a nest stand in the room before it, in a crypt with several boss rooms (fey-rs #859) *)
          let nest_guard_errors =
            let nests =
              if spec.generator = `Crypt && spec.maze = None && spec.sewer = None
              then Mapgen_check.boss_rooms spec
              else 0
            in
            List.filter_map
              (fun (id, (b : Data.Generator_t.anchor_binding)) ->
                let ordinal = Option.value b.ordinal ~default:0 in
                if b.slot <> `NestGuard || (nests >= 2 && ordinal < nests)
                then None
                else
                  Some
                    (Printf.sprintf
                       "Stage %s: anchor %s is bound to NestGuard %d, but its generator lays %d nests (a crypt with two or more Boss rooms)"
                       stage_name
                       id
                       ordinal
                       nests))
              bindings
          in
          (* a patrol circuit is a loop of a maze's paths (fey-rs #541): no other generator lays one, a maze lays at most
             [patrol_circuits], and the spawn point bound to one is a point where one monster spawns, once *)
          let patrol_errors =
            let patrols =
              List.filter (fun (_, (b : Data.Generator_t.anchor_binding)) -> b.slot = `PatrolLoop) bindings
            in
            let fail fmt = Printf.ksprintf (fun m -> Printf.sprintf "Stage %s: %s" stage_name m) fmt in
            match spec.maze with
            | None ->
              List.map
                (fun (id, _) -> fail "anchor %s is bound to the PatrolLoop slot, which only a maze generator lays" id)
                patrols
            | Some maze ->
              let cap = maze.patrol_circuits in
              let binding_errors =
                List.concat_map
                  (fun (id, (b : Data.Generator_t.anchor_binding)) ->
                    (match List.assoc_opt id anchor_entities with
                     | Some (`SpawnPoint { Data.Anchor_t.team = None; radius = None; _ }) -> []
                     | Some (`SpawnPoint { Data.Anchor_t.team = None; radius = Some _; _ }) ->
                       [ fail "patrol anchor %s has a radius; a patrol spawn point is a point" id ]
                     | _ -> [ fail "anchor %s is bound to the PatrolLoop slot, which only a monster SpawnPoint may be" id ])
                    @
                    if every b
                    then (
                      match b.min_count with
                      | Some n when n > cap -> [ fail "patrol anchor %s asks for %d circuits, the maze lays at most %d" id n cap ]
                      | _ -> [])
                    else (
                      let ordinal = Option.value b.ordinal ~default:0 in
                      if ordinal >= cap
                      then [ fail "patrol anchor %s has ordinal %d, the maze lays at most %d circuits" id ordinal cap ]
                      else []))
                  patrols
              in
              let spawn_errors =
                List.concat_map
                  (fun (d : Data.Entity_t.entity_definition_internal) ->
                    match d with
                    | `Quest { entity = quest; _ } when quest.stage = stage_reference ->
                      let quest_name = ref_string (Dataset.entity_reference_of_entity_definition d) in
                      let spawns, repeaters = spawns_and_repeaters quest.root in
                      List.concat_map
                        (fun (id, _) ->
                          let here = List.filter (fun (s : Data.Spawn_t.spawn) -> s.anchor.id = id) spawns in
                          let count = List.length here in
                          (if count > 1
                           then [ fail "quest %s spawns %d times at patrol anchor %s, which takes one monster" quest_name count id ]
                           else [])
                          @ List.concat_map
                              (fun (s : Data.Spawn_t.spawn) ->
                                (if s.spawn_count <> 1
                                 then
                                   [ fail "quest %s spawns %d at patrol anchor %s, which takes one monster" quest_name s.spawn_count id ]
                                 else [])
                                @
                                if s.tier_adds = Some true
                                then [ fail "quest %s adds tier adds at patrol anchor %s" quest_name id ]
                                else [])
                              here
                          @ List.filter_map
                              (fun (kind, (a : Data.Common_t.entity_reference)) ->
                                if a.id = id then Some (fail "quest %s starts %s at patrol anchor %s" quest_name kind id) else None)
                              repeaters)
                        patrols
                    | _ -> [])
                  definitions
              in
              binding_errors @ spawn_errors
          in
          let bindings_counted = List.filter (fun (_, b) -> not (every b)) bindings in
          let ordinal_errors =
            let slots =
              List.sort_uniq
                compare
                (List.map (fun (_, (b : Data.Generator_t.anchor_binding)) -> b.slot) bindings_counted)
            in
            List.filter_map
              (fun slot ->
                let ordinals =
                  List.sort
                    compare
                    (List.filter_map
                       (fun (_, (b : Data.Generator_t.anchor_binding)) ->
                         if b.slot = slot
                         then Some (Option.value b.ordinal ~default:0)
                         else None)
                       bindings_counted)
                in
                if ordinals = List.init (List.length ordinals) Fun.id
                then None
                else
                  Some
                    (Printf.sprintf
                       "Stage %s: the ordinals of the %s anchors are %s, they must be 0..n-1 without repeats"
                       stage_name
                       (Base.String.strip
                          ~drop:(fun c -> c = '"')
                          (Data.Generator_j.string_of_anchor_slot slot))
                       (String.concat ", " (List.map string_of_int ordinals))))
              slots
          in
          let quest_errors =
            List.concat_map
              (fun (d : Data.Entity_t.entity_definition_internal) ->
                match d with
                | `Quest { entity = quest; _ } when quest.stage = stage_reference ->
                  let quest_name = ref_string (Dataset.entity_reference_of_entity_definition d) in
                  (match Mapgen_check.demands quest bindings with
                   | Error unbound ->
                     List.map
                       (fun id ->
                         Printf.sprintf
                           "Quest %s names anchor %s, which has no binding on its generated stage %s"
                           quest_name
                           id
                           stage_name)
                       unbound
                   | Ok demands ->
                     let raised = Mapgen_check.apply_demands spec demands in
                     (* only what the demands add: problems the spec has alone are reported once above *)
                     let base = Mapgen_check.spec_problems ~prefab spec in
                     List.filter_map
                       (fun m ->
                         if List.mem m base
                         then None
                         else
                           Some
                             (Printf.sprintf
                                "Quest %s cannot run on generated stage %s: %s"
                                quest_name
                                stage_name
                                m))
                       (Mapgen_check.spec_problems ~prefab raised))
                | _ -> [])
              definitions
          in
          spec_errors @ class_errors @ unbound_errors @ every_errors @ gate_errors @ nest_guard_errors @ patrol_errors @ ordinal_errors
          @ quest_errors
        | _ -> [])
      definitions
  in
  prefab_errors @ stage_errors
;;

let daylight_errors definitions =
  let references =
    List.filter_map
      (fun (definition : Data.Entity_t.entity_definition_internal) -> match definition with
        | `Stage { id; entity = { look = Some { light = { tone_reference = Some true; _ }; _ }; _ }; _ } ->
          Some id
        | _ -> None)
      definitions
  in
  match references with
  | [] | [_] -> []
  | _ -> [ "Multiple stage daylight references: " ^ String.concat ", " references ]
;;

let validate_entity_definitions dataset =
  let reachability_closed_errors = Dataset.unreached_set_closure_errors dataset in
  let unreached_entity_errors = Dataset.unreached_entity_errors dataset in
  let missing_code_key_root_errors =
    Dataset.reachability_root_key_errors (take_definitions dataset)
  in
  let entity_definition_references = extract_entity_reference_definition dataset in
  let entity_reference_definitions_duplication_errors =
    List.filter
      (fun entity_reference ->
        List.length
          (List.filter (fun er -> er = entity_reference) entity_definition_references)
        > 1)
      entity_definition_references
  in
  let entity_reference_definitions_error_messages =
    List.map
      (fun er -> "Duplicate definitions: " ^ Data.Common_j.string_of_entity_reference er)
      entity_reference_definitions_duplication_errors
  in
  let entity_references = extract_entity_reference dataset in
  let entity_definition_reference_missing_errors =
    List.filter
      (fun entity_reference ->
        not @@ List.mem entity_reference entity_definition_references)
      entity_references
  in
  let entity_reference_error_messages =
    List.map
      (fun er -> "Entity reference not found: " ^ Data.Common_j.string_of_entity_reference er)
      entity_definition_reference_missing_errors
  in
  let anchor_ownership_errors = anchor_ownership_error_messages (take_definitions dataset) in
  let chest_errors = chest_error_messages (take_definitions dataset) in
  let quest_anchor_subset_errors =
    quest_anchor_subset_error_messages (take_definitions dataset)
  in
  let quest_completability_errors =
    quest_completability_error_messages (take_definitions dataset)
  in
  let interact_errors = interact_error_messages (take_definitions dataset) in
  let drop_table_errors = drop_table_error_messages (take_definitions dataset) in
  let tier_errors = tier_error_messages (take_definitions dataset) in
  let curse_errors = curse_error_messages (take_definitions dataset) in
  let basic_attack_swing_errors = basic_attack_swing_error_messages (take_definitions dataset) in
  let text_length_errors = text_length_error_messages (take_definitions dataset) in
  let generator_errors = generator_error_messages (take_definitions dataset) in
  let carried_body_errors = carried_body_error_messages (take_definitions dataset) in
  let anchor_scale_errors = anchor_scale_error_messages (take_definitions dataset) in
  let channel_errors = channel_error_messages (take_definitions dataset) in
  let run_ending_errors = run_ending_error_messages (take_definitions dataset) in
  let parked_quest_errors = parked_quest_error_messages (take_definitions dataset) in
  let rehome_errors = rehome_error_messages (take_definitions dataset) in
  let escalation_errors = escalation_error_messages (take_definitions dataset) in
  let aggro_spawn_errors = aggro_spawn_error_messages (take_definitions dataset) in
  let ambient_spawn_errors = ambient_spawn_error_messages (take_definitions dataset) in
  let animal_area_errors = animal_area_error_messages (take_definitions dataset) in
  let status_errors = Status_check.error_messages dataset.definitions in
  let called_errors = Called_check.error_messages (take_definitions dataset) in
  let conversion_errors = conversion_error_messages (take_definitions dataset) in
  let character_sheet_errors = character_sheet_error_messages (take_definitions dataset) in
  let auto_attack_errors = auto_attack_error_messages (take_definitions dataset) in
  let rota_errors = rota_error_messages (take_definitions dataset) in
  let division_errors = division_error_messages (take_definitions dataset) in
  let kit_wear_errors = kit_wear_error_messages (take_definitions dataset) in
  let free_skill_errors = free_skill_error_messages (take_definitions dataset) in
  let personal_pool_errors = personal_pool_error_messages (take_definitions dataset) in
  let armour_errors =
    armour_error_messages (take_definitions dataset)
    @ replacement_error_messages (take_definitions dataset)
  in
  let combo_errors = card_combo_error_messages (take_definitions dataset) in
  let cleanse_errors = cleanse_error_messages (take_definitions dataset) in
  let attack_voice_errors = attack_voice_error_messages (take_definitions dataset) in
  let delirium_errors = delirium_error_messages (take_definitions dataset) in
  let rule_status_errors = rule_status_error_messages (take_definitions dataset) in
  let weapon_passive_errors = weapon_passive_error_messages (take_definitions dataset) in
  let errors =
    List.map
      (fun message ->
        { origin_location = __LOC__;
          file_path = "Unknown file path... post-processing error.";
          error = Some (Atdgen_runtime.Util.Validation.error ~msg:message [])
        })
      (entity_reference_definitions_error_messages
       @ entity_reference_error_messages
       @ reachability_closed_errors
       @ unreached_entity_errors
       @ escort_character_errors (take_definitions dataset)
       @ missing_code_key_root_errors
       @ daylight_errors (take_definitions dataset)
       @ anchor_ownership_errors
       @ chest_errors
       @ drain_errors (take_definitions dataset)
       @ quest_anchor_subset_errors
       @ quest_completability_errors
       @ interact_errors
       @ drop_table_errors
       @ tier_errors
       @ curse_errors
       @ basic_attack_swing_errors
       @ text_length_errors
       @ generator_errors
       @ carried_body_errors
       @ anchor_scale_errors
       @ preview_projectile_error_messages (take_definitions dataset)
       @ ring_projectile_error_messages (take_definitions dataset)
       @ scatter_projectile_error_messages (take_definitions dataset)
       @ channel_errors
       @ run_ending_errors
       @ parked_quest_errors
       @ rehome_errors
       @ escalation_errors
       @ aggro_spawn_errors
       @ ambient_spawn_errors
       @ animal_area_errors
       @ status_errors
       @ called_errors
       @ conversion_errors
       @ character_sheet_errors
       @ attack_voice_errors
       @ auto_attack_errors
       @ rota_errors
       @ division_errors
       @ kit_wear_errors
       @ free_skill_errors
       @ personal_pool_errors
       @ armour_errors
       @ combo_errors
       @ cleanse_errors
       @ delirium_errors
       @ weapon_passive_errors
       @ rule_status_errors)
  in
  { dataset with errors = errors @ dataset.errors }
;;
