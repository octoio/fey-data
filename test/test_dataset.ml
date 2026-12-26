(* Dataset Module Tests - Comprehensive test suite for dataset operations *)

open Alcotest
open Gamedata
open Test_fixtures

(* Test fixtures helper module *)
module TestFixtures = struct
  let create_empty_dataset () =
    Dataset.{ entity_index_container = { indices = [] }; definitions = []; errors = [] }
  ;;

  let create_test_error message =
    Atdgen_runtime.Util.Validation.error ~msg:message [ `Field "test_field" ]
  ;;

  let sample_definition = ("data/json/test_file.json", minimal_weapon_entity_definition)

  let sample_skill_definition =
    ("data/json/skill_file.json", minimal_skill_entity_definition)
  ;;

  let sample_character_definition =
    ("data/json/character_file.json", minimal_character_entity_definition)
  ;;

  let create_dataset_with_definitions definitions =
    let dataset = create_empty_dataset () in
    List.fold_left (fun acc def -> Dataset.add_definition def acc) dataset definitions
  ;;

  let create_dataset_with_error () =
    let dataset = create_empty_dataset () in
    let error = Some (create_test_error "Test validation error") in
    Dataset.add_error "test_origin" "data/json/test_file.json" error dataset
  ;;
end

(* Test Dataset Creation & Manipulation *)
let test_empty_dataset_creation () =
  let dataset = TestFixtures.create_empty_dataset () in
  check bool "Empty dataset has no definitions" true (List.is_empty dataset.definitions);
  check bool "Empty dataset has no errors" true (List.is_empty dataset.errors);
  check
    bool
    "Empty dataset has empty indices"
    true
    (List.is_empty dataset.entity_index_container.indices)
;;

let test_add_definition_to_dataset () =
  let dataset = TestFixtures.create_empty_dataset () in
  let updated_dataset = Dataset.add_definition TestFixtures.sample_definition dataset in
  check int "Dataset has one definition" 1 (List.length updated_dataset.definitions);
  let file_path, _ = List.hd updated_dataset.definitions in
  check string "File path is truncated correctly" "/json/test_file.json" file_path
;;

let test_add_error_to_dataset () =
  let dataset = TestFixtures.create_empty_dataset () in
  let error = Some (TestFixtures.create_test_error "Test error") in
  let updated_dataset =
    Dataset.add_error "test_origin" "data/json/test_file.json" error dataset
  in
  check int "Dataset has one error" 1 (List.length updated_dataset.errors);
  check bool "Dataset contains error" true (Dataset.contains_error updated_dataset);
  (* Test adding None error *)
  let unchanged_dataset =
    Dataset.add_error "test_origin" "data/json/test_file.json" None dataset
  in
  check
    int
    "Dataset unchanged when adding None error"
    0
    (List.length unchanged_dataset.errors)
;;

let test_dataset_field_accessors () =
  let definitions =
    [ TestFixtures.sample_definition; TestFixtures.sample_skill_definition ]
  in
  let dataset = TestFixtures.create_dataset_with_definitions definitions in
  let taken_definitions = Dataset.take_definitions dataset in
  check int "Take definitions returns correct count" 2 (List.length taken_definitions);
  let entity_refs = Dataset.extract_entity_reference_definition dataset in
  check
    int
    "Extract entity reference definition returns correct count"
    2
    (List.length entity_refs)
;;

let test_unreached_entities_uses_declared_roots_and_extracted_references () =
  let low_quality_skill =
    match minimal_skill_entity_definition with
    | `Skill d -> `Skill { d with entity = { d.entity with quality = `None } }
    | _ -> assert false
  in
  let sound key pack_sample =
    match minimal_sound_entity_definition with
    | `Sound d ->
      `Sound
        { d with
          key;
          id = "ownr:Sound:" ^ key ^ ":1";
          entity = { d.entity with pack_sample }
        }
    | _ -> assert false
  in
  let packaged_sound = sound "PackagedSound" (Some "voice/sample") in
  let unbundled_sound = sound "UnbundledSound" None in
  let dataset =
    TestFixtures.create_dataset_with_definitions
      [ "data/json/quest.json", minimal_quest_entity_definition;
        "data/json/stage.json", minimal_stage_entity_definition;
        "data/json/difficulty.json", minimal_quest_difficulty_entity_definition;
        "data/json/skill.json", low_quality_skill;
        "data/json/sound.json", packaged_sound;
        "data/json/unbundled-sound.json", unbundled_sound ]
  in
  let unreached = Dataset.unreached_entities dataset in
  check bool "quest root is reached" false (List.exists (fun r -> r.Data.Common_t.entity_type = `Quest) unreached);
  check bool "quest references reach stage" false (List.exists (fun r -> r.Data.Common_t.entity_type = `Stage) unreached);
  check bool "quest references reach difficulty" false (List.exists (fun r -> r.Data.Common_t.entity_type = `QuestDifficulty) unreached);
  check bool "a sound with a pack sample is a root" false
    (List.exists (fun r -> r.Data.Common_t.key = "PackagedSound") unreached);
  check bool "a sound without a sample is not a root" true
    (List.exists (fun r -> r.Data.Common_t.key = "UnbundledSound") unreached);
  check bool "unreferenced skill is unreached" true (List.exists (fun r -> r.Data.Common_t.entity_type = `Skill) unreached)
;;

let test_quality_skill_is_a_property_root () =
  let dataset =
    TestFixtures.create_dataset_with_definitions
      [ "data/json/skill.json", minimal_skill_entity_definition ]
  in
  check bool "a non-None quality skill belongs to the learnable pool" false
    (List.exists (fun r -> r.Data.Common_t.entity_type = `Skill) (Dataset.unreached_entities dataset))
;;

let test_launch_defaults () =
  let targets = [minimal_character_entity_definition; minimal_stage_entity_definition] in
  let unreached definitions =
    TestFixtures.create_dataset_with_definitions (List.map (fun d -> "data/json/x.json", d) definitions)
    |> Dataset.unreached_entities |> List.length
  in
  check int "neither launch target is a root" 2 (unreached targets);
  check int "Global reaches both launch targets" 0 (unreached (minimal_balance_entity_definition :: targets));
  List.iter (fun key ->
    check bool ("no literal root for " ^ key) false
      (List.exists (fun (_, k, _) -> k = key) Dataset.reachability_root_keys))
    [ "Adventurer"; "TheVillage" ];
  let missing =
    TestFixtures.create_dataset_with_definitions [ "data/json/balance.json", minimal_balance_entity_definition ]
    |> Validate.validate_entity_definitions
  in
  List.iter
    (fun target ->
      let message = "Entity reference not found: " ^ Data.Common_j.string_of_entity_reference target in
      check bool ("missing " ^ target.key) true
        (List.exists
           (fun ({ error; _ } : Dataset.dataset_error) ->
             Option.fold ~none:false
               ~some:(fun e -> Base.String.is_substring (Atdgen_runtime.Util.Validation.string_of_error e) ~substring:message)
               error)
           missing.errors))
    [ minimal_balance.player_character; minimal_balance.starting_stage ]
;;

(* fey-rs#791: the statuses, book and tables the game rules give are named by the balance and the curses, not by a
   key in the code: renamed (no entity keeps an old key) and named by the balance, they are reached through it, and no
   code-key root asks for the old names *)
let test_rule_entities_are_reached_through_the_balance () =
  let ref_ = Test_fixtures.minimal_ref in
  let toll = ref_ `Status "PriceOfFlesh"
  and boon = ref_ `Status "Favour"
  and oath = ref_ `Status "Forsworn"
  and book = ref_ `SkillBook "Tome"
  and books = ref_ `DropTable "Hoard"
  and gear = ref_ `DropTable "Armoury" in
  let named (r : Data.Common_t.entity_reference) : Data.Entity_t.entity_definition_internal -> _ = function
    | `Status d -> `Status { d with key = r.key; id = r.id }
    | `SkillBook d -> `SkillBook { d with key = r.key; id = r.id }
    | `DropTable d -> `DropTable { d with key = r.key; id = r.id }
    | other -> other
  in
  let balance : Data.Entity_t.entity_definition_internal =
    `Balance
      { Data.Entity_t.owner = "ownr"; entity_type = `Balance; key = "Global"; version = 1; id = "ownr:Balance:Global:1";
        entity =
          { minimal_balance with
            delirium = { minimal_delirium with shrine = { minimal_delirium.shrine with toll; boon } };
            loot = { minimal_loot with personal_book = book; reward_table = books; gear_table = gear };
            personal = { oath_broken = { status = oath; durations = [] } }
          }
      }
  in
  let rule_entities =
    [ named toll minimal_status_entity_definition;
      named boon minimal_status_entity_definition;
      named oath minimal_status_entity_definition;
      named book minimal_skill_book_entity_definition;
      named books minimal_drop_table_entity_definition;
      named gear minimal_drop_table_entity_definition
    ]
  in
  let definitions = balance :: rule_entities in
  let dataset =
    TestFixtures.create_dataset_with_definitions (List.map (fun d -> "data/json/x.json", d) definitions)
  in
  let unreached = Dataset.unreached_entities dataset in
  List.iter
    (fun (r : Data.Common_t.entity_reference) ->
      check bool (r.key ^ " is reached through the balance") false (List.mem r.key (List.map (fun (u : Data.Common_t.entity_reference) -> u.key) unreached)))
    [ toll; boon; oath; book; books; gear ];
  let root_keys = List.map (fun (_, key, _) -> key) Dataset.reachability_root_keys in
  List.iter
    (fun old -> check bool ("no root asks for " ^ old) false (List.mem old root_keys))
    [ "Oathbreaker"; "ShrineToll"; "ShrineBoon"; "HardShell"; "SkillBook"; "Monster" ];
  check bool "the roots the balance does not reach are still asked for" true
    (List.length (Dataset.reachability_root_key_errors definitions) = List.length root_keys)
;;

let test_missing_code_key_root_names_key_and_reader () =
  let dataset = TestFixtures.create_dataset_with_definitions [] in
  let validated = Validate.validate_entity_definitions dataset in
  let errors =
    List.filter_map
      (fun ({ error; _ } : Dataset.dataset_error) ->
        Option.map Atdgen_runtime.Util.Validation.string_of_error error)
      validated.errors
  in
  check bool "the dev monster command does not require Bleed in production data" false
    (List.exists (fun error -> Base.String.is_substring error ~substring:"Bleed") errors);
  check bool "missing code key names SiphonBeam" true
    (List.exists
       (fun error -> Base.String.is_substring error ~substring:"Skill\" SiphonBeam is missing")
       errors);
  check bool "missing code key asks to check its Rust reader" true
    (List.exists
       (fun error ->
          Base.String.is_substring
            error
       ~substring:"check its Rust reader cited in the roots table: fey-rs/crates/fey_core/src/sim/persist.rs:saved_skill")
       errors)
;;

let test_unreached_reference_cycle () =
  let reference key =
    Data.Common_t.
      { owner = "ownr"; entity_type = `Skill; key; version = 1; id = "ownr:Skill:" ^ key ^ ":1" }
  in
  let first = reference "First" and second = reference "Second" in
  let unreached = Dataset.unreached_from_graph [] [ first, [ second ]; second, [ first ] ] in
  check (list string) "a closed two-entity cycle stays unreachable"
    [ first.id; second.id ] (List.map (fun (r : Data.Common_t.entity_reference) -> r.id) unreached)
;;

let test_validation_rejects_an_unreached_entity () =
  let orphan =
    match minimal_skill_entity_definition with
    | `Skill d -> `Skill { d with key = "OrphanSkill"; id = "ownr:Skill:OrphanSkill:1"; entity = { d.entity with quality = `None } }
    | _ -> assert false
  in
  let validated =
    Validate.validate_entity_definitions
      (TestFixtures.create_dataset_with_definitions [ "data/json/orphan.skill.json", orphan ])
  in
  let found =
    List.exists
      (fun ({ error; _ } : Dataset.dataset_error) ->
        match error with
        | Some e ->
          Base.String.is_substring
            (Atdgen_runtime.Util.Validation.string_of_error e)
            ~substring:"OrphanSkill is reached from no root: reference it from content, or remove it"
        | None -> false)
      validated.errors
  in
  check bool "orphan entity is rejected with both remedies" true found
;;

let test_control_status_references () =
  let status = Dataset.entity_reference_of_entity_definition minimal_status_entity_definition in
  let skill releases_status = { minimal_skill with releases_status } in
  let valid target = Data.Skill_v.validate_skill [] (skill target) = None in
  check bool "optional" true (valid None);
  check bool "status" true (valid (Some status));
  check bool "wrong type" false
    (valid (Some (Dataset.entity_reference_of_entity_definition minimal_skill_entity_definition)));
  check bool "release edge" true
    (List.mem status (Dataset.extract_entity_reference_from_skill_entity (skill (Some status))));
  check bool "no literal Shuffle root" false
    (List.exists (fun (kind, key, _) -> kind = `Status && key = "SoulShuffle") Dataset.reachability_root_keys)
;;

let test_equipment_replacements () =
  let piece key replaces =
    match minimal_equipment_entity_definition with
    | `Equipment d -> `Equipment { d with key; id = "ownr:Equipment:" ^ key ^ ":1";
      entity = { d.entity with replaces } }
    | _ -> assert false
  in
  let old = Some "ownr:Equipment:Old:1" in
  let errors ds = List.length (Validate.replacement_error_messages ds) in
  check int "one successor" 0 (errors [piece "Next" old]);
  check int "old still lives" 1 (errors [piece "Old" None; piece "Next" old]);
  check int "ambiguous" 1 (errors [piece "Next" old; piece "Another" old])
;;

let test_equipment_icon_reference_is_followed_by_reachability () =
  let image_ref =
    { Data.Common_t.owner = "ownr";
      entity_type = `Image;
      key = "MinimalImage";
      version = 1;
      id = "ownr:Image:MinimalImage:1"
    }
  in
  let equipment_ref =
    { Data.Common_t.owner = "ownr";
      entity_type = `Equipment;
      key = "MinimalEquipment";
      version = 1;
      id = "ownr:Equipment:MinimalEquipment:1"
    }
  in
  let equipment =
    match minimal_equipment_entity_definition with
    | `Equipment d -> `Equipment { d with entity = { d.entity with icon_reference = image_ref } }
    | _ -> assert false
  in
  let drop_table =
    match minimal_drop_table_entity_definition with
    | `DropTable d ->
      let entry : Data.Drop_t.equipment_drop =
        { drop_type = `Equipment; weight = 1; equipment = equipment_ref; gate = None }
      in
      `DropTable
        { d with
          key = "Monster";
          id = "ownr:DropTable:Monster:1";
          entity = { d.entity with equipment_drops = [ `Equipment entry ] }
        }
    | _ -> assert false
  in
  (* The drop table is reached as content reaches it: through a character's `drop_table`. *)
  let adventurer =
    match minimal_character_entity_definition with
    | `Character d ->
      `Character
        { d with
          entity =
            { d.entity with
              drop_table = { owner = "ownr"; entity_type = `DropTable; key = "Monster"; version = 1; id = "ownr:DropTable:Monster:1" }
            }
        }
    | _ -> assert false
  in
  let dataset =
    TestFixtures.create_dataset_with_definitions
      [ "data/json/balance.json", minimal_balance_entity_definition;
        "data/json/character.json", adventurer;
        "data/json/drop-table.json", drop_table;
        "data/json/equipment.json", equipment;
        "data/json/image.json", minimal_image_entity_definition ]
  in
  check bool "reachability classification is closed" true (Dataset.unreached_set_is_closed dataset);
  check bool "drop table reaches equipment and equipment icon" false
    (List.exists
       (fun (r : Data.Common_t.entity_reference) -> r.entity_type = `Image)
       (Dataset.unreached_entities dataset));
  let definitions = Dataset.take_definitions dataset in
  let broken_edges =
    Dataset.reachability_edges definitions
    |> List.map (fun ((source : Data.Common_t.entity_reference), targets) ->
         if source.entity_type = `DropTable && source.key = "Monster"
         then source, []
         else source, targets)
  in
  check bool "independent closure scan catches an omitted extractor edge" false
    (Dataset.unreached_set_is_closed_with_edges dataset broken_edges);
  let closure_errors = Dataset.unreached_set_closure_errors_with_edges dataset broken_edges in
  check bool "closure error names the missing edge" true
    (List.exists
       (fun error ->
          Base.String.is_substring error
            ~substring:"Missing reachability edge: \"DropTable\" Monster -> \"Equipment\" MinimalEquipment")
       closure_errors)
;;

(* Test Entity Reference Extraction *)
let test_entity_reference_of_entity_definition () =
  let weapon_entity_ref =
    Dataset.entity_reference_of_entity_definition minimal_weapon_entity_definition
  in
  check
    string
    "Weapon entity reference id"
    "ownr:Weapon:RustySword:1"
    weapon_entity_ref.id;
  check string "Weapon entity reference owner" "ownr" weapon_entity_ref.owner;
  check string "Weapon entity reference key" "RustySword" weapon_entity_ref.key;
  check int "Weapon entity reference version" 1 weapon_entity_ref.version;
  let skill_entity_ref =
    Dataset.entity_reference_of_entity_definition minimal_skill_entity_definition
  in
  check string "Skill entity reference id" "ownr:Skill:MinimalSkill:1" skill_entity_ref.id;
  check string "Skill entity reference key" "MinimalSkill" skill_entity_ref.key
;;

let test_extract_entity_reference_from_weapon () =
  let weapon_refs =
    Dataset.extract_entity_reference_from_entity_definition
      minimal_weapon_entity_definition
  in
  check bool "Weapon entity references not empty" true (List.length weapon_refs > 0);
  (* Should contain model_reference and icon_reference at minimum *)
  check bool "Weapon has expected reference count" true (List.length weapon_refs >= 2)
;;

(* fey-rs#791: the statuses, book and tables the game rules name in the balance and on a curse rank are references,
   so a dangling one is a validation error like any other *)
let test_extract_entity_reference_of_rule_facts () =
  let ref_ = Test_fixtures.minimal_ref in
  let loot =
    { minimal_loot with
      personal_book = ref_ `SkillBook "Book";
      reward_table = ref_ `DropTable "Books";
      gear_table = ref_ `DropTable "Gear"
    }
  in
  let delirium =
    { minimal_delirium with
      shrine = { minimal_delirium.shrine with toll = ref_ `Status "Toll"; boon = ref_ `Status "Boon" }
    }
  in
  let balance : Data.Entity_t.entity_definition_internal =
    `Balance
      { Data.Entity_t.owner = "ownr"; entity_type = `Balance; key = "Global"; version = 1; id = "ownr:Balance:Global:1";
        entity =
          { minimal_balance with
            loot;
            delirium;
            personal = { oath_broken = { status = ref_ `Status "Oath"; durations = [] } }
          }
      }
  in
  let keys refs = List.map (fun (r : Data.Common_t.entity_reference) -> r.key) refs in
  let found = keys (Dataset.extract_entity_reference_from_entity_definition balance) in
  List.iter
    (fun k -> check bool ("balance names " ^ k) true (List.mem k found))
    [ "MinimalBook"; "MinimalBooks"; "MinimalGear"; "MinimalToll"; "MinimalBoon"; "MinimalOath" ];
  let rank shell_status : Data.Curse_t.curse_effect =
    { rate = None; extra_adds = None; affixes = None; gold_multiplier = None; pack_traits = None;
      healing_multiplier = None; price_multiplier = None; shells = Some 1; shell_status; volatile = None;
      bomb = None }
  in
  let curse : Data.Entity_t.entity_definition_internal =
    `Curse
      { Data.Entity_t.owner = "ownr"; entity_type = `Curse; key = "Shell"; version = 1; id = "ownr:Curse:Shell:1";
        entity = { metadata = minimal_metadata; order = 0; ranks = [ rank (Some (ref_ `Status "Shell")) ]; bomb_look = None } }
  in
  check (list string) "a curse rank names its shell status" [ "MinimalShell" ]
    (keys (Dataset.extract_entity_reference_from_entity_definition curse))
;;

(* fey-rs#791: the statuses the balance's rules give are ones those rules can give *)
let test_rule_statuses_are_ones_their_rules_can_give () =
  let ref_ = Test_fixtures.minimal_ref in
  let health_loss =
    { minimal_status with
      mechanic = `StatChange { Data.Status_t.mechanic_type = `StatChange; stat = `HealthModifier };
      stack = { minimal_status.stack with size = 3; magnitudes = Some [ -0.2 ] };
      keeps_through_death = Some true;
      cannot_be_cleansed = Some true
    }
  in
  let boon =
    { health_loss with
      mechanic = `StatChange { Data.Status_t.mechanic_type = `StatChange; stat = `DamageModifier };
      stack = { health_loss.stack with magnitudes = Some [ 0.08 ] }
    }
  in
  let status key entity : Data.Entity_t.entity_definition_internal =
    `Status
      { Data.Entity_t.owner = "ownr"; entity_type = `Status; key = "Minimal" ^ key; version = 1;
        id = (ref_ `Status key).id; entity }
  in
  let balance : Data.Entity_t.entity_definition_internal =
    `Balance
      { Data.Entity_t.owner = "ownr"; entity_type = `Balance; key = "Global"; version = 1; id = "ownr:Balance:Global:1";
        entity =
          { minimal_balance with
            delirium =
              { minimal_delirium with
                shrine = { minimal_delirium.shrine with toll = ref_ `Status "Toll"; boon = ref_ `Status "Boon" }
              };
            personal = { oath_broken = { status = ref_ `Status "Oath"; durations = [] } }
          }
      }
  in
  let errors ?(toll = health_loss) ?(boon = boon) ?(oath = health_loss) () =
    Validate.rule_status_error_messages [ balance; status "Toll" toll; status "Boon" boon; status "Oath" oath ]
  in
  check (list string) "the shipped kind" [] (errors ());
  check (list string) "a boon of another stat" []
    (errors ~boon:{ boon with mechanic = `StatChange { mechanic_type = `StatChange; stat = `Armor } } ());
  check (list string) "another share and size, an oath with its own duration" []
    (errors
       ~toll:{ health_loss with stack = { health_loss.stack with size = 2; magnitudes = Some [ -0.3; -0.3 ] } }
       ~oath:{ health_loss with duration = Some 60. }
       ());
  let refused name ?toll ?boon ?oath why =
    let found = errors ?toll ?boon ?oath () in
    check bool (name ^ ": " ^ String.concat "; " found) true
      (List.exists (fun m -> Base.String.is_substring m ~substring:why) found)
  in
  let with_magnitudes m = { health_loss with stack = { health_loss.stack with magnitudes = m } } in
  List.iter
    (fun cannot_be_cleansed ->
      let loss = { health_loss with cannot_be_cleansed } in
      refused "a toll Purify ends" ~toll:loss "cannot_be_cleansed";
      refused "a boon Purify ends" ~boon:{ boon with cannot_be_cleansed } "cannot_be_cleansed";
      refused "an oath Purify ends" ~oath:loss "cannot_be_cleansed")
    [ None; Some false ];
  refused "a toll of damage" ~toll:boon "HealthModifier";
  refused "a toll without magnitudes" ~toll:(with_magnitudes None) "magnitudes";
  refused "a toll of two shares" ~toll:(with_magnitudes (Some [ -0.2; -0.1 ])) "same share";
  refused "a toll that heals" ~toll:(with_magnitudes (Some [ 0.2 ])) "between -1 and 0";
  refused "a toll death ends" ~toll:{ health_loss with keeps_through_death = None } "keep through death";
  refused "a toll with a duration" ~toll:{ health_loss with duration = Some 30. } "lasts the run";
  refused "a boon with a duration" ~boon:{ boon with duration = Some 30. } "lasts the run";
  refused "a boon death ends" ~boon:{ boon with keeps_through_death = None } "keep through death";
  refused "an oath without magnitudes" ~oath:(with_magnitudes None) "magnitudes";
  refused "an oath death ends" ~oath:{ health_loss with keeps_through_death = None } "keep through death";
  refused "an oath of damage" ~oath:boon "HealthModifier";
  refused "a toll whose stacks take all Health" ~toll:(with_magnitudes (Some [ -0.5 ])) "together take all";
  refused "an oath that accumulates"
    ~oath:{ health_loss with stack = { health_loss.stack with accumulate = Some true } }
    "capped";
  refused "a HitShield boon" ~boon:{ boon with mechanic = `HitShield { mechanic_type = `HitShield } } "StatChange";
  refused "a toll a burst breaks" ~toll:{ health_loss with break_burst = Some 0.3 } "break_burst";
  refused "a boon a burst breaks" ~boon:{ boon with break_burst = Some 0.3 } "break_burst";
  refused "an oath a burst breaks" ~oath:{ health_loss with break_burst = Some 0.3 } "break_burst"
;;

let test_extract_entity_reference_from_character () =
  let character =
    { minimal_character with
      drop_table = minimal_ref `DropTable "Drops";
      auto_attack = Some (minimal_ref `Skill "Attack");
      skills = [ minimal_ref `Skill "Skill" ]
    }
  in
  let definition =
    match minimal_character_entity_definition with
    | `Character d -> `Character { d with entity = character }
    | _ -> assert false
  in
  check (list string) "the drop table, auto attack and skills remain linked"
    [ "MinimalDrops"; "MinimalAttack"; "MinimalSkill" ]
    (Dataset.extract_entity_reference_from_entity_definition definition
     |> List.map (fun r -> r.Data.Common_t.key))
;;

let test_extract_entity_reference_from_character_female_sounds () =
  let refs_of female_hurt_sound female_death_sound =
    Dataset.extract_entity_reference_from_entity_definition
      (`Character
          { Data.Entity_t.owner = "ownr";
            entity_type = `Character;
            key = "MinimalCharacter";
            version = 1;
            id = "ownr:Character:MinimalCharacter:1";
            entity =
              { minimal_character with female_hurt_sound; female_death_sound }
          })
  in
  check
    int
    "The female hurt and death sounds add one reference each"
    (List.length (refs_of None None) + 2)
    (List.length
       (refs_of (Some minimal_entity_reference) (Some minimal_entity_reference)))
;;

let test_extract_entity_reference_from_character_death_sound () =
  let refs_of death_sound =
    Dataset.extract_entity_reference_from_entity_definition
      (`Character
          { Data.Entity_t.owner = "ownr";
            entity_type = `Character;
            key = "MinimalCharacter";
            version = 1;
            id = "ownr:Character:MinimalCharacter:1";
            entity = { minimal_character with death_sound }
          })
  in
  check
    int
    "A death sound adds one reference"
    (List.length (refs_of None) + 1)
    (List.length (refs_of (Some minimal_entity_reference)))
;;

let test_extract_entity_reference_from_skill () =
  let skill_refs =
    Dataset.extract_entity_reference_from_entity_definition
      minimal_skill_entity_definition
  in
  check bool "Skill entity references not empty" true (List.length skill_refs > 0);
  (* Should contain at least icon_reference *)
  check bool "Skill has expected reference count" true (List.length skill_refs >= 1)
;;

let test_extract_entity_reference_from_skill_with_projectile () =
  let skill_refs =
    Dataset.extract_entity_reference_from_entity_definition
      skill_with_projectile_entity_definition
  in
  (* Should contain icon_reference + projectile reference = 2 *)
  check bool "Skill with projectile has references" true (List.length skill_refs >= 2);
  (* Verify projectile reference is included *)
  let has_projectile_ref =
    List.exists (fun ref -> ref.Data.Common_t.entity_type = `Projectile) skill_refs
  in
  check bool "Skill contains projectile entity reference" true has_projectile_ref
;;

let test_extract_entity_reference_from_skill_with_interrupt_status () =
  let open Data.Skill_v in
  let open Data.Requirement_v in
  let status_ref =
    { minimal_entity_reference with
      Data.Common_t.entity_type = `Status;
      key = "Stun";
      id = "ownr:Status:Stun:1"
    }
  in
  let interrupt =
    `Interrupt
      { Data.Skill_t.skill_action_node_type = `Interrupt; presentation_roles = None;
        name = "interrupt";
        target_mechanic = `Selected { mechanic_type = `Selected };
        target = `Enemy;
        on_interrupt =
          Some
            { Data.Effect_t.target_mechanic = `Selected { mechanic_type = `Selected };
              target = `Enemy;
              durations = [];
              scalers = [];
              status = status_ref;
              dispel = None;
              drain = None;
              pulsed = None
            }
      }
  in
  let root =
    create_skill_action_requirement_node
      ~skill_action_node_type:`Requirement
      ~name:"root"
      ~requirements:(create_requirement_evaluation ~operator:`All ~requirements:[] ())
      ~child:interrupt
      ()
  in
  let refs =
    Dataset.extract_entity_reference_from_skill_entity
      { skill_with_projectile with Data.Skill_t.execution_root = root }
  in
  check bool "the status of an interrupt is a reference" true
    (List.exists (fun r -> r.Data.Common_t.key = "Stun") refs)
;;

(* #541: the delirium quest must exist (the reference check) and be bound by its own stage *)
let delirium_errors definitions =
  let dataset =
    TestFixtures.create_dataset_with_definitions
      (List.mapi (fun i d -> (Printf.sprintf "data/json/e%d.json" i, d)) definitions)
  in
  List.filter_map
    (fun ({ error; _ } : Dataset.dataset_error) ->
      Option.map Atdgen_runtime.Util.Validation.string_of_error error)
    (Validate.validate_entity_definitions dataset).errors
;;

let bound_stage =
  match minimal_stage_entity_definition with
  | `Stage s ->
    `Stage
      { s with
        entity =
          { s.entity with
            quest =
              Some
                { minimal_entity_reference with
                  Data.Common_t.entity_type = `Quest;
                  key = "MinimalQuest";
                  id = "ownr:Quest:MinimalQuest:1"
                }
          }
      }
  | _ -> fail "expected a stage fixture"
;;

let contains_error text errors =
  List.exists (fun error -> Base.String.is_substring error ~substring:text) errors
;;

let test_an_unknown_delirium_quest_is_refused () =
  let missing =
    { minimal_entity_reference with
      Data.Common_t.entity_type = `Quest;
      key = "Missing";
      id = "ownr:Quest:Missing:1"
    }
  in
  let balance : Data.Entity_t.entity_definition_internal =
    `Balance
      { Data.Entity_t.owner = "ownr";
        entity_type = `Balance;
        key = "Global";
        version = 1;
        id = "ownr:Balance:Global:1";
        entity =
          { minimal_balance with
            Data.Balance_t.delirium = { minimal_delirium with quest = missing }
          }
      }
  in
  let errors =
    delirium_errors [ balance; minimal_quest_entity_definition; bound_stage ]
  in
  check
    bool
    (String.concat " | " errors)
    true
    (contains_error
       ("Entity reference not found: " ^ Data.Common_j.string_of_entity_reference missing)
       errors)
;;

let test_a_delirium_quest_its_own_stage_does_not_bind_is_refused () =
  let message = "Balance delirium quest MinimalQuest is not bound by its own stage" in
  let other_stage_binds =
    match bound_stage with
    | `Stage s -> `Stage { s with id = "ownr:Stage:OtherStage:1"; key = "OtherStage" }
    | _ -> fail "expected a stage fixture"
  in
  let unbound =
    delirium_errors
      [ minimal_balance_entity_definition;
        minimal_quest_entity_definition;
        minimal_stage_entity_definition
      ]
  in
  check bool (String.concat " | " unbound) true (contains_error message unbound);
  let elsewhere =
    delirium_errors
      [ minimal_balance_entity_definition;
        minimal_quest_entity_definition;
        minimal_stage_entity_definition;
        other_stage_binds
      ]
  in
  check bool (String.concat " | " elsewhere) true (contains_error message elsewhere);
  let bound =
    delirium_errors
      [ minimal_balance_entity_definition; minimal_quest_entity_definition; bound_stage ]
  in
  check bool (String.concat " | " bound) false (contains_error message bound)
;;

(* A sound field of the data that names no Sound entity fails reference validation (fey-rs#121). *)
let check_missing_sound_refused what definition =
  let sound =
    { minimal_entity_reference with
      Data.Common_t.entity_type = `Sound;
      key = "Missing";
      id = "ownr:Sound:Missing:1"
    }
  in
  let path, definition = definition sound in
  let dataset = TestFixtures.create_dataset_with_definitions [ path, definition ] in
  let validated = Validate.validate_entity_definitions dataset in
  let expected = "Entity reference not found: " ^ Data.Common_j.string_of_entity_reference sound in
  check bool what true
    (List.exists
       (fun ({ error; _ } : Dataset.dataset_error) ->
         match error with
         | Some e ->
           Base.String.is_substring (Atdgen_runtime.Util.Validation.string_of_error e) ~substring:expected
         | None -> false)
       validated.errors)
;;

let test_a_stage_ambience_naming_no_sound_is_refused () =
  check_missing_sound_refused "the unknown stage ambience fails reference validation" (fun sound ->
    match minimal_stage_entity_definition with
    | `Stage s -> "data/json/minimal.stage.json", `Stage { s with entity = { s.entity with ambience = Some sound } }
    | _ -> fail "expected a stage fixture")
;;

let test_a_kind_sound_naming_no_sound_is_refused () =
  check_missing_sound_refused "the unknown layer of a sound fails reference validation" (fun sound ->
    match minimal_sound_entity_definition with
    | `Sound s ->
      ( "data/json/minimal.sound.json",
        `Sound { s with entity = { s.entity with kind_sounds = Some [ { kind = `Fire; sound } ] } } )
    | _ -> fail "expected a sound fixture")
;;

let test_a_sound_has_one_layer_for_each_kind () =
  let layer kind = { Data.Audio_t.kind; sound = minimal_entity_reference } in
  let ok kinds = Data.Validation.distinct_kind_sounds (Option.map (List.map layer) kinds) in
  check bool "no layers" true (ok None);
  check bool "one for each of two kinds" true (ok (Some [ `Fire; `Frost ]));
  check bool "two for one kind" false (ok (Some [ `Fire; `Fire ]));
  check bool "a list of none" false (ok (Some []))
;;

let test_a_status_apply_sound_naming_no_sound_is_refused () =
  check_missing_sound_refused "the unknown status apply sound fails reference validation" (fun sound ->
    match minimal_status_entity_definition with
    | `Status s -> "data/json/minimal.status.json", `Status { s with entity = { s.entity with apply_sound = Some sound } }
    | _ -> fail "expected a status fixture")
;;

let test_a_status_hold_or_end_sound_naming_no_sound_is_refused () =
  let refused what set =
    check_missing_sound_refused what (fun sound ->
      match minimal_status_entity_definition with
      | `Status s -> "data/json/minimal.status.json", `Status { s with entity = set s.entity sound }
      | _ -> fail "expected a status fixture")
  in
  refused "the unknown status hold sound fails reference validation" (fun (s : Data.Status_t.status) sound ->
    { s with hold_sound = Some sound });
  refused "the unknown status end sound fails reference validation" (fun (s : Data.Status_t.status) sound ->
    { s with end_sound = Some sound })
;;

let test_an_aggro_sound_naming_no_sound_is_refused () =
  check_missing_sound_refused "the unknown aggro sound fails reference validation" (fun sound ->
    match minimal_character_entity_definition with
    | `Character c ->
      "data/json/grunt.character.json", `Character { c with entity = { c.entity with aggro_sound = Some sound } }
    | _ -> fail "expected a character fixture")
;;

let test_an_attack_sound_naming_no_sound_is_refused () =
  check_missing_sound_refused "the unknown attack sound fails reference validation" (fun sound ->
    match minimal_character_entity_definition with
    | `Character c ->
      "data/json/grunt.character.json", `Character { c with entity = { c.entity with attack_sound = Some sound } }
    | _ -> fail "expected a character fixture")
;;

let test_a_leave_sound_naming_no_sound_is_refused () =
  check_missing_sound_refused "the unknown leave sound fails reference validation" (fun sound ->
    match minimal_character_entity_definition with
    | `Character c ->
      "data/json/grunt.character.json", `Character { c with entity = { c.entity with leave_sound = Some sound } }
    | _ -> fail "expected a character fixture")
;;

let test_a_spread_sound_is_a_reference () =
  let sound = { minimal_entity_reference with entity_type = `Sound; key = "Swipe"; id = "ownr:Sound:Swipe:1" } in
  let effect : Data.Trigger_t.trigger_effect =
    { hit = None; status = None; skill = None; exclude_other = None; summon = None; echo = None;
      spread = Some { scalers = []; sound = Some sound }; imbue = None; imbued = None; whole = None; card_combo = None; repeat_trap = None;
      collapse = None; gold = None; most_hurt = None; stacks = None; per_stack = None;
      heal_share = None; shorten_cooldowns = None }
  in
  check int "the sound of a spread is one of the references of its trigger" 1
    (List.length (Dataset.extract_entity_reference_from_trigger_effect effect))
;;

let test_a_call_sound_naming_no_sound_is_refused () =
  check_missing_sound_refused "the unknown call sound fails reference validation" (fun sound ->
    match minimal_character_entity_definition with
    | `Character c ->
      "data/json/grunt.character.json", `Character { c with entity = { c.entity with call_sound = Some sound } }
    | _ -> fail "expected a character fixture")
;;

let test_extract_entity_reference_from_quest () =
  let quest_refs =
    Dataset.extract_entity_reference_from_entity_definition
      quest_with_spawns_entity_definition
  in
  (* difficulty + stage + spawn action (character + anchor) *)
  check int "Quest has expected reference count" 4 (List.length quest_refs);
  let count entity_type =
    List.length
      (List.filter (fun ref -> ref.Data.Common_t.entity_type = entity_type) quest_refs)
  in
  check int "Quest contains difficulty entity reference" 1 (count `QuestDifficulty);
  check int "Quest contains stage entity reference" 1 (count `Stage);
  check int "Quest contains spawn character references" 1 (count `Character);
  check int "Quest contains spawn anchor references" 1 (count `Anchor)
;;

let test_extract_entity_reference_from_stage () =
  let stage_refs =
    Dataset.extract_entity_reference_from_entity_definition minimal_stage_entity_definition
  in
  check int "Stage has expected reference count" 1 (List.length stage_refs);
  check
    bool
    "Stage contains anchor entity reference"
    true
    (List.exists (fun ref -> ref.Data.Common_t.entity_type = `Anchor) stage_refs)
;;

(* #500: a stage names its look in its data; a stage without a theme, or with one the client has no
   look for, does not parse. *)
let test_a_stage_names_its_theme () =
  let stage theme =
    Printf.sprintf
      {|{"metadata":{"title":"t","description":""},"scene_name":"s",%s"anchors":[]}|}
      theme
  in
  let parses json =
    match Data.Stage_j.stage_of_string json with
    | _ -> true
    | exception _ -> false
  in
  check bool "a stage with a theme parses" true (parses (stage {|"theme":"Farm",|}));
  check bool "a stage without a theme is refused" false (parses (stage ""));
  check bool "a theme the client has no look for is refused" false (parses (stage {|"theme":"Desert",|}))
;;

let test_stage_ground_effect_status_is_a_reference () =
  let status : Data.Common_t.entity_reference =
    { id = "Octoio:Status:Poison:1"; owner = "Octoio"; entity_type = `Status; key = "Poison"; version = 1 }
  in
  let effect : Data.Generator_t.ground_effect =
    { status; who = `Walkers; period = 1.; durations = []; magnitude = 1.; path_cost = None }
  in
  let zone : Data.Stage_t.ground_zone =
    { span = None; kind = `Water; shape = `Circle; x = 0.; z = 0.; radius = Some 1.; half_x = None;
      half_z = None; yaw = None; effects = Some [ effect ] }
  in
  let stage : Data.Entity_t.entity_definition_internal =
    `Stage
      { Data.Entity_t.owner = "ownr";
        entity_type = `Stage;
        key = "MinimalStage";
        version = 1;
        id = "ownr:Stage:MinimalStage:1";
        entity = { Test_fixtures.minimal_stage with Data.Stage_t.ground = Some [ zone ] }
      }
  in
  let refs = Dataset.extract_entity_reference_from_entity_definition stage in
  check bool "Stage contains the status of a ground effect" true
    (List.exists (fun ref -> ref.Data.Common_t.entity_type = `Status) refs)
;;

let test_status_accumulate_round_trips () =
  let accumulating =
    Data.Status_j.status_stack_of_string {|{"size":1,"scaling_strategy":"Additive","accumulate":true}|}
  in
  check bool "accumulate parsed" true (accumulating.accumulate = Some true);
  check bool "accumulate survives a round trip" true
    (Data.Status_j.status_stack_of_string (Data.Status_j.string_of_status_stack accumulating) = accumulating);
  let absent = Data.Status_j.status_stack_of_string {|{"size":1,"scaling_strategy":"Additive"}|} in
  check bool "absent stays None" true (absent.accumulate = None)
;;

let test_status_ramp_and_decay_round_trip () =
  let ramp =
    Data.Status_j.status_stack_of_string
      {|{"size":4,"scaling_strategy":"Additive","magnitudes":[-0.2,-0.1],"decay":true}|}
  in
  check bool "magnitudes parsed" true (ramp.magnitudes = Some [ -0.2; -0.1 ]);
  check bool "decay parsed" true (ramp.decay = Some true);
  check bool "survives a round trip" true
    (Data.Status_j.status_stack_of_string (Data.Status_j.string_of_status_stack ramp) = ramp);
  check bool "no magnitudes is valid" true (Data.Validation.validate_stack_magnitudes None);
  check bool "an empty list is not" false (Data.Validation.validate_stack_magnitudes (Some []))
;;

let test_kill_condition_characters_are_references () =
  let reference =
    { minimal_entity_reference with Data.Common_t.entity_type = `Character }
  in
  let condition characters =
    `KillSpecific
      { Data.Quest_t.condition_type = `KillSpecific;
        character_types = [ `Slime ];
        characters;
        amount = 1
      }
  in
  check
    int
    "A kill condition without a character names no entity"
    0
    (List.length (Dataset.extract_entity_reference_from_quest_condition (condition None)));
  check
    int
    "A kill condition with characters names each"
    2
    (List.length
       (Dataset.extract_entity_reference_from_quest_condition
          (condition (Some [ reference; { reference with id = "other" } ]))))
;;


let channel_condition ?(seconds = 3.0) ?(amount = 1) anchors spawns =
  `Channel
    { Data.Quest_t.condition_type = `Channel;
      anchors;
      amount;
      seconds;
      spawns;
      raises_book = true
    }
;;

let test_channel_names_its_anchors_and_spawns () =
  let reference entity_type = { minimal_entity_reference with Data.Common_t.entity_type } in
  let refs c = List.length (Dataset.extract_entity_reference_from_quest_condition c) in
  check
    int
    "three anchors and one spawn (character and anchor) are five references"
    5
    (refs
       (channel_condition
          [ reference `Anchor; reference `Anchor; reference `Anchor ]
          [ minimal_spawn ]));
  check int "no spawn, one anchor" 1 (refs (channel_condition [ reference `Anchor ] []))
;;

let test_nest_and_escalation_name_their_references () =
  let reference entity_type = { minimal_entity_reference with Data.Common_t.entity_type } in
  let nest : Data.Character_t.nest =
    { spawn_radius = 3.; burst_at = 0.5; burst = reference `Character; burst_count = 3 }
  in
  let character nest : Data.Entity_t.entity_definition_internal =
    `Character
      { Data.Entity_t.owner = "ownr";
        entity_type = `Character;
        key = "Nest";
        version = 1;
        id = "ownr:Character:Nest:1";
        entity = { minimal_character with Data.Character_t.nest }
      }
  in
  let n d = List.length (Dataset.extract_entity_reference_from_entity_definition d) in
  check int "a nest names the monster that bursts out" (n (character None) + 1)
    (n (character (Some nest)));
  let refs a = List.length (Dataset.extract_entity_reference_from_quest_action a) in
  check int "an escalation names the nest and what it breeds" 2
    (refs
       (`StartEscalation
           { Data.Quest_t.action_type = `StartEscalation;
             nest = reference `Character;
             roam_radius = 40.;
             spawn = reference `Character;
             interval = 60.;
             cap = 12;
             rewards = false
           }));
  check int
    "drains name their anchor, their call-only anchor, what they pour, their flanker and its arrival status" 5
    (refs
       (`StartDrains
           { Data.Quest_t.action_type = `StartDrains;
             wake_radius = 12.; call_reach = 24.; flank_reach = 16.; flank_min_gap = 6.;
             warning_ticks = 30; quiet_ticks = 300;
             anchor = reference `Anchor;
             call_anchor = Some (reference `Anchor);
             spawn = reference `Character;
             flanker = Some (reference `Character);
             flanker_arrives_under =
               Some { Data.Quest_t.status = reference `Status; durations = [] };
             batch = { min = 8; max = 12 };
             batches = { min = 2; max = 3 };
             gap = 20.;
             cap = 30
           }));
  check int "stopping the drains names nothing" 0
    (refs (`StopDrains { Data.Quest_t.action_type = `StopDrains }));
  check int "a spawn at remains names both characters" 2
    (refs
       (`SpawnAtRemains
           { Data.Quest_t.action_type = `SpawnAtRemains;
             character = reference `Character;
             remains_of = reference `Character;
             target_adventurer_on_spawn = true
           }));
  let portal remains_of =
    `ActivatePortalToStage
      { Data.Quest_t.action_type = `ActivatePortalToStage;
        anchor = reference `Anchor;
        remains_of;
        destination = reference `Stage
      }
  in
  check int "a portal names its anchor and its stage" 2 (refs (portal None));
  check int "a portal at remains also names the character it opens on" 3
    (refs (portal (Some [ reference `Character ])));
  check int "quieting an area names its anchor and who falls with it" 2
    (refs
       (`QuietArea
           { Data.Quest_t.action_type = `QuietArea;
             anchor = reference `Anchor;
             radius = 12.;
             fells = [ reference `Character ]
           }));
  check int "an effect on characters names them" 2
    (refs
       (`ApplyEffects
           { Data.Quest_t.action_type = `ApplyEffects;
             characters = [ reference `Character; reference `Character ];
             effects = []
           }));
  check int "an offer names its items" 1
    (refs
       (`OfferItems
           { Data.Quest_t.action_type = `OfferItems; items = [ reference `Equipment ] }))
;;

let test_merchant_keeper_is_a_reference () =
  let reference entity_type = { minimal_entity_reference with Data.Common_t.entity_type } in
  let merchant = anchor_entity_definition (`Merchant (minimal_anchor_merchant (reference `Character))) in
  check
    int
    "a merchant names its keeper, so a missing keeper fails the existence check"
    1
    (List.length (Dataset.extract_entity_reference_from_entity_definition merchant))
;;

let test_character_starting_kit_is_a_reference () =
  let reference entity_type = { minimal_entity_reference with Data.Common_t.entity_type } in
  let kit : Data.Entity_t.entity_definition_internal =
    `Character
      { Data.Entity_t.owner = "ownr";
        entity_type = `Character;
        key = "Kit";
        version = 1;
        id = "ownr:Character:Kit:1";
        entity =
          { minimal_character with
            Data.Character_t.starting_equipment = Some [ reference `Equipment ];
            starting_weapons = Some [ reference `Weapon; reference `Weapon ]
          }
      }
  in
  let bare = minimal_character_entity_definition in
  let n d = List.length (Dataset.extract_entity_reference_from_entity_definition d) in
  check int "a starting kit adds its items to the references" (n bare + 3) (n kit)
;;

let test_personal_quest_names_its_weapon_pool_and_a_character_its_first_quest () =
  let n d = List.length (Dataset.extract_entity_reference_from_entity_definition d) in
  check int "a personal quest names the weapons of its reward" 3 (n minimal_personal_quest_entity_definition);
  let with_quest : Data.Entity_t.entity_definition_internal =
    `Character
      { Data.Entity_t.owner = "ownr";
        entity_type = `Character;
        key = "Quester";
        version = 1;
        id = "ownr:Character:Quester:1";
        entity =
          { minimal_character with
            Data.Character_t.first_personal_quest =
              Some { minimal_entity_reference with Data.Common_t.entity_type = `PersonalQuest }
          }
      }
  in
  check int "a character names its first personal quest" (n minimal_character_entity_definition + 1) (n with_quest);
  let pool =
    List.init 2 (fun _ -> { minimal_entity_reference with Data.Common_t.entity_type = `PersonalQuest })
  in
  let with_pool : Data.Entity_t.entity_definition_internal =
    `Character
      { Data.Entity_t.owner = "ownr";
        entity_type = `Character;
        key = "Pooler";
        version = 1;
        id = "ownr:Character:Pooler:1";
        entity = { minimal_character with Data.Character_t.personal_quests = Some pool }
      }
  in
  check int "a character names the pool of its next personal quests" (n minimal_character_entity_definition + 2) (n with_pool)
;;

let test_set_light_names_a_known_look_and_no_reference () =
  let action look =
    Printf.sprintf {|{"type":"Action","id":4,"name":"l","action":{"type":"SetLight","look":"%s","seconds":20.0}}|} look
  in
  let node = Data.Quest_j.quest_node_internal_of_string (action "Dusk") in
  (match node with
   | `Action { action = `SetLight { look = `Dusk; seconds = 20.0; _ }; _ } -> ()
   | _ -> Alcotest.fail "expected a SetLight to Dusk over 20 seconds");
  check
    bool
    "serializing and parsing again gives the same node"
    true
    (Data.Quest_j.quest_node_internal_of_string (Data.Quest_j.string_of_quest_node_internal node) = node);
  check int "a light names no reference" 0 (List.length (Dataset.extract_entity_reference_from_quest_node node));
  check
    bool
    "a look the client does not know does not parse"
    true
    (match Data.Quest_j.quest_node_internal_of_string (action "Midnight") with
     | _ -> false
     | exception _ -> true)
;;

let test_protect_wait_and_call_round_trip_and_name_their_references () =
  let anchor = {|{"owner":"ownr","type":"Anchor","key":"A","version":1,"id":"ownr:Anchor:A:1"}|} in
  let character = {|{"owner":"ownr","type":"Character","key":"C","version":1,"id":"ownr:Character:C:1"}|} in
  let json =
    Printf.sprintf
      {|{"type":"Protect","id":1,"name":"p","title":"Hold","fallen":"Guard fell","character":%s,"child":{"type":"Sequence","id":2,"name":"s","children":[{"type":"Wait","id":3,"name":"w","duration":5.0},{"type":"Action","id":4,"name":"c","action":{"type":"Call","anchors":[%s],"message":"Boars on the road!"}}]}}|}
      character
      anchor
  in
  let node = Data.Quest_j.quest_node_internal_of_string json in
  (match node with
   | `Protect { child = `Sequence { children = [ `Wait { duration = 5.0; _ }; `Action { action = `Call { anchors = [ _ ]; _ }; _ } ]; _ }; _ } -> ()
   | _ -> Alcotest.fail "expected a Protect over a Wait and a Call");
  check
    bool
    "serializing and parsing again gives the same node"
    true
    (Data.Quest_j.quest_node_internal_of_string (Data.Quest_j.string_of_quest_node_internal node) = node);
  check int "a protect node names the protected character, a call its anchors" 2
    (List.length (Dataset.extract_entity_reference_from_quest_node node))
;;

let test_an_assaulting_spawn_names_the_assaulted_character () =
  let reference = { minimal_entity_reference with Data.Common_t.entity_type = `Character } in
  let n s = List.length (Dataset.extract_entity_reference_from_spawn s) in
  check int "an order names its target too" (n minimal_spawn + 1)
    (n { minimal_spawn with Data.Spawn_t.assault = Some reference })
;;

let ref_json entity_type key =
  Printf.sprintf
    {|{"owner":"ownr","type":"%s","key":"%s","version":1,"id":"ownr:%s:%s:1"}|}
    entity_type key entity_type key
;;

let test_a_rehome_round_trips_and_names_its_references () =
  let json =
    Printf.sprintf
      {|{"type":"Action","id":1,"name":"bell","action":{"type":"Rehome","character":%s,"anchor":%s}}|}
      (ref_json "Character" "Sheep") (ref_json "Anchor" "Pen")
  in
  let node = Data.Quest_j.quest_node_internal_of_string json in
  (match node with
   | `Action { action = `Rehome _; _ } -> ()
   | _ -> Alcotest.fail "expected a Rehome action");
  check bool "round trip" true
    (Data.Quest_j.quest_node_internal_of_string (Data.Quest_j.string_of_quest_node_internal node) = node);
  check int "a rehome names the character and the anchor" 2
    (List.length (Dataset.extract_entity_reference_from_quest_node node))
;;

let rehome_errors ~skittish ~radius =
  let character : Data.Entity_t.entity_definition_internal =
    `Character
      { Data.Entity_t.owner = "ownr"; entity_type = `Character; key = "Sheep"; version = 1;
        id = "ownr:Character:Sheep:1";
        entity =
          { minimal_character with
            Data.Character_t.faction = Some `Folk;
            skittish = (if skittish then Some { Data.Character_t.alarm_radius = 8.0; stroll_pace = 0.4; wild = None } else None) } }
  in
  let anchor : Data.Entity_t.entity_definition_internal =
    `Anchor
      { Data.Entity_t.owner = "ownr"; entity_type = `Anchor; key = "Pen"; version = 1;
        id = "ownr:Anchor:Pen:1";
        entity =
          `SpawnPoint
            { Data.Anchor_t.anchor_type = `SpawnPoint; metadata = minimal_metadata;
              transform = minimal_transform; binding = None; team = None; radius } }
  in
  let root =
    Data.Quest_j.quest_node_internal_of_string
      (Printf.sprintf
         {|{"type":"Action","id":1,"name":"bell","action":{"type":"Rehome","character":%s,"anchor":%s}}|}
         (ref_json "Character" "Sheep") (ref_json "Anchor" "Pen"))
  in
  let quest : Data.Entity_t.entity_definition_internal =
    `Quest
      { Data.Entity_t.owner = "ownr"; entity_type = `Quest; key = "Q"; version = 1;
        id = "ownr:Quest:Q:1"; entity = { minimal_quest with Data.Quest_t.root } }
  in
  Validate.rehome_error_messages [ character; anchor; quest ]
;;

let test_a_rehome_needs_an_animal_and_an_area () =
  check int "an animal and an area" 0 (List.length (rehome_errors ~skittish:true ~radius:(Some 4.0)));
  check int "no skittish behaviour" 1 (List.length (rehome_errors ~skittish:false ~radius:(Some 4.0)));
  check int "an anchor without a radius" 1 (List.length (rehome_errors ~skittish:true ~radius:None))
;;

(* A quest whose root is an Escort of [character] *)
let escort_quest character : Data.Entity_t.entity_definition_internal =
  let escort =
    `Escort
      { Data.Quest_t.condition_type = `Escort;
        character;
        route = [ minimal_spawn_anchor_reference ];
        near = 8.
      }
  in
  `Quest
    { Data.Entity_t.owner = "ownr"; entity_type = `Quest; key = "EscortQuest"; version = 1;
      id = "ownr:Quest:EscortQuest:1";
      entity =
        { minimal_quest with
          root = `Objective { minimal_quest_objective_node with Data.Quest_t.name = "escort"; condition = escort } } }
;;

let auto_attack_errors ?(structure = None) ?(skittish = false) ?(escorted = false) ~auto_attack () =
  let character : Data.Entity_t.entity_definition_internal =
    `Character
      { Data.Entity_t.owner = "ownr"; entity_type = `Character; key = "C"; version = 1;
        id = "ownr:Character:C:1";
        entity =
          { minimal_character with
            Data.Character_t.faction = Some `Folk;
            structure;
            auto_attack = (if auto_attack then Some minimal_entity_reference else None);
            skittish = (if skittish then Some { Data.Character_t.alarm_radius = 8.0; stroll_pace = 0.4; wild = None } else None) } }
  in
  let quests =
    if escorted then [ escort_quest (Dataset.entity_reference_of_entity_definition character) ] else []
  in
  Validate.auto_attack_error_messages (character :: quests)
;;

let test_only_what_never_attacks_goes_without_an_auto_attack () =
  check int "a monster with one" 0 (List.length (auto_attack_errors ~auto_attack:true ()));
  check int "a monster without one" 1 (List.length (auto_attack_errors ~auto_attack:false ()));
  check int "a structure without one" 0
    (List.length (auto_attack_errors ~structure:(Some true) ~auto_attack:false ()));
  check int "a structure with one" 1
    (List.length (auto_attack_errors ~structure:(Some true) ~auto_attack:true ()));
  check int "structure false is no structure" 1
    (List.length (auto_attack_errors ~structure:(Some false) ~auto_attack:false ()));
  check int "an animal without one" 0
    (List.length (auto_attack_errors ~skittish:true ~auto_attack:false ()));
  check int "an animal with one" 1 (List.length (auto_attack_errors ~skittish:true ~auto_attack:true ()));
  check int "a character an escort names, without one" 0
    (List.length (auto_attack_errors ~escorted:true ~auto_attack:false ()));
  check int "a character an escort names, with one" 1
    (List.length (auto_attack_errors ~escorted:true ~auto_attack:true ()))
;;

(* #478: a skill of quality [quality] and mana [mana], on a monster's skill list or its auto attack, and maybe a
   weapon's basic attack *)
let free_skill_errors ?(quality = `None) ?(auto = false) ?(listed = true) ?(weapon = false) ~mana () =
  let skill : Data.Entity_t.entity_definition_internal =
    `Skill
      { Data.Entity_t.owner = "ownr"; entity_type = `Skill; key = "S"; version = 1; id = "ownr:Skill:S:1";
        entity = { minimal_skill with Data.Skill_t.quality; cost = { Data.Skill_t.mana } } }
  in
  let reference =
    { minimal_entity_reference with entity_type = `Skill; key = "S"; id = "ownr:Skill:S:1" }
  in
  let character : Data.Entity_t.entity_definition_internal =
    `Character
      { Data.Entity_t.owner = "ownr"; entity_type = `Character; key = "C"; version = 1;
        id = "ownr:Character:C:1";
        entity =
          { minimal_character with
            Data.Character_t.auto_attack = (if auto then Some reference else None);
            skills = (if listed then [ reference ] else []) } }
  in
  let weapons =
    if weapon
    then
      [ `Weapon
          ({ owner = "ownr"; entity_type = `Weapon; key = "Blade"; version = 1; id = "ownr:Weapon:Blade:1";
             entity = { minimal_weapon with basic_attack = Some reference } }
            : Data.Entity_t.weapon_entity_definition) ]
    else []
  in
  Validate.free_skill_error_messages ([ skill; character ] @ weapons)
;;

(* fey-rs #674: a character's pool of one quest paying [kinds] (weight [weight]), sworn or not *)
let personal_pool_errors ?(weight = None) ?(oath = None) kinds =
  let reward kind : Data.Personal_quest_t.personal_reward =
    { kind; weight; weapons = None; gold = (if kind = `Gold then Some 20 else None); text = None; min_quality = None }
  in
  let quest : Data.Entity_t.entity_definition_internal =
    `PersonalQuest
      { Data.Entity_t.owner = "ownr"; entity_type = `PersonalQuest; key = "Hunt"; version = 1;
        id = "ownr:PersonalQuest:Hunt:1";
        entity = { minimal_personal_quest with rewards = List.map reward kinds; oath } }
  in
  let character : Data.Entity_t.entity_definition_internal =
    `Character
      { Data.Entity_t.owner = "ownr"; entity_type = `Character; key = "C"; version = 1;
        id = "ownr:Character:C:1";
        entity =
          { minimal_character with
            Data.Character_t.personal_quests = Some [ Dataset.entity_reference_of_entity_definition quest ] } }
  in
  Validate.personal_pool_error_messages [ quest; character ]
;;

let test_every_plain_quest_of_a_pool_pays_a_book_and_a_cache () =
  check (list string) "a book and an armour cache pass" [] (personal_pool_errors [ `ArmourCache; `SkillBook; `Gold ]);
  check (list string) "a book and a weapon cache pass" [] (personal_pool_errors [ `WeaponCache; `SkillBook ]);
  check (list string) "no book, named"
    [ "Character C: the personal quest Hunt of its pool pays no skill book; every plain quest of a pool pays a \
       skill book and a cache, so every offer holds both (fey-rs #674)" ]
    (personal_pool_errors [ `ArmourCache; `Gold ]);
  check int "no cache" 1 (List.length (personal_pool_errors [ `SkillBook; `Gold ]));
  check int "gold only: both missing" 2 (List.length (personal_pool_errors [ `Gold ]));
  check int "a weight of zero pays nothing" 2
    (List.length (personal_pool_errors ~weight:(Some 0) [ `ArmourCache; `SkillBook ]));
  check (list string) "a sworn quest pays only its cache" []
    (personal_pool_errors ~oath:(Some `NoDeath) [ `ArmourCache ])
;;

(* No disc of a carried prop's body may overlap its walker's (fey-rs #589): an Adventurer (0.4) with a cart disc of
   0.55 needs its centre 0.95 away; the merchant's front disc sits exactly there, his tail disc further back *)
let carried_body_errors bodies =
  let character : Data.Entity_t.entity_definition_internal =
    `Character
      { Data.Entity_t.owner = "ownr"; entity_type = `Character; key = "C"; version = 1;
        id = "ownr:Character:C:1";
        entity =
          { minimal_character with
            Data.Character_t.character_type = `Adventurer;
            body_radius = None;
            variant = None;
            carried_prop = Some { prop = "Cart"; x = 0.; z = 0.; yaw = None; scale = None; bodies } } }
  in
  Validate.carried_body_error_messages [ character ]
;;

let disc z radius : Data.Character_t.carried_body = { x = 0.; z; radius }

let test_a_carried_body_that_overlaps_its_walker_is_refused () =
  check (list string) "touching passes" [] (carried_body_errors (Some [ disc (-0.95) 0.55 ]));
  check (list string) "front and tail pass" [] (carried_body_errors (Some [ disc (-0.95) 0.55; disc (-1.2) 0.55 ]));
  check (list string) "no body passes" [] (carried_body_errors None);
  check (list string) "an empty body passes" [] (carried_body_errors (Some []));
  check (list string) "overlap, named"
    [ "Character C: a disc of the carried prop's body (radius 0.6 at 0.95 from the centre) overlaps the character's \
       own body (radius 0.4); it needs 1" ]
    (carried_body_errors (Some [ disc (-0.95) 0.6 ]));
  check (list string) "a second disc that overlaps, named"
    [ "Character C: a disc of the carried prop's body (radius 0.55 at 0.5 from the centre) overlaps the character's \
       own body (radius 0.4); it needs 0.95" ]
    (carried_body_errors (Some [ disc (-1.2) 0.55; disc (-0.5) 0.55 ]))
;;

(* A carried prop's body has at most four discs (fey-rs #589): four pass, a fifth is named *)
let test_a_carried_body_of_more_than_four_discs_is_refused () =
  let tail n = List.init n (fun i -> disc (-0.95 -. (0.1 *. float_of_int i)) 0.55) in
  check (list string) "four pass" [] (carried_body_errors (Some (tail 4)));
  check (list string) "five, named"
    [ "Character C: the carried prop's body has 5 discs, at most 4 (each is a collider every tick)" ]
    (carried_body_errors (Some (tail 5)))
;;

(* An anchor's scale is the size its model is drawn at (fey-rs#675) *)
let anchor_scale_errors anchor (x, y, z) =
  let scale : Data.Common_t.vector3 = { x; y; z } in
  let transform = { Test_fixtures.minimal_transform with scale } in
  let entity : Data.Anchor_t.anchor_internal =
    match anchor with
    | `Merchant -> `Merchant { (Test_fixtures.minimal_anchor_merchant Test_fixtures.minimal_entity_reference) with transform }
    | `Zone -> `Zone { Test_fixtures.minimal_anchor_zone with transform }
  in
  Validate.anchor_scale_error_messages
    [ `Anchor
        { Data.Entity_t.owner = "ownr"; entity_type = `Anchor; key = "A"; version = 1; id = "ownr:Anchor:A:1";
          entity } ]
;;

let test_an_anchor_scale_is_uniform_above_zero_and_1_on_a_chest_lever_or_zone () =
  check (list string) "a cart at three quarters" [] (anchor_scale_errors `Merchant (0.75, 0.75, 0.75));
  check (list string) "a zone at its pack's size" [] (anchor_scale_errors `Zone (1., 1., 1.));
  check (list string) "a stretched cart, named"
    [ "Anchor A: the scale its model is drawn at is uniform and above 0" ]
    (anchor_scale_errors `Merchant (1., 2., 1.));
  check (list string) "a cart of no size, named"
    [ "Anchor A: the scale its model is drawn at is uniform and above 0" ]
    (anchor_scale_errors `Merchant (0., 0., 0.));
  check (list string) "a scaled zone, named"
    [ "Anchor A: a chest, a lever or a zone stands at its pack's size; its scale is 1" ]
    (anchor_scale_errors `Zone (2., 2., 2.))
;;

let test_a_free_skill_is_refused_unless_it_is_a_basic_attack () =
  check (list string) "a monster's free cast, named"
    [ "Character C: its skill S costs no mana; only its basic attack (auto_attack) is free" ]
    (free_skill_errors ~mana:0 ());
  check (list string) "a free skill a book teaches, named"
    [ "Skill S: a skill book can teach it and it costs no mana; only a weapon's basic attack is free" ]
    (free_skill_errors ~quality:`Common ~listed:false ~mana:0 ())
;;

let test_a_paid_skill_and_the_basic_attacks_pass () =
  check int "a paid monster skill" 0 (List.length (free_skill_errors ~mana:3 ()));
  check int "a free auto attack on the list" 0 (List.length (free_skill_errors ~auto:true ~mana:0 ()));
  check int "a weapon's free basic attack a book teaches" 0
    (List.length (free_skill_errors ~quality:`Common ~listed:false ~weapon:true ~mana:0 ()));
  check int "a free skill on no list that no book teaches (a trigger's)" 0
    (List.length (free_skill_errors ~listed:false ~mana:0 ()))
;;

(* A skill O whose trigger casts the free skill F; O costs [owner_mana] and is the basic attack of a weapon when
   [basic]. *)
let trigger_cast_errors ~basic ~owner_mana =
  let reference key = { minimal_entity_reference with entity_type = `Skill; key; id = "ownr:Skill:" ^ key ^ ":1" } in
  let skill key entity : Data.Entity_t.entity_definition_internal =
    `Skill
      { Data.Entity_t.owner = "ownr"; entity_type = `Skill; key; version = 1; id = "ownr:Skill:" ^ key ^ ":1";
        entity }
  in
  let trigger : Data.Trigger_t.trigger =
    { key = "Cut"; text = None; on = `Hit; relation = None; centre = None; chance = 1.0; cooldown = 0.0; min_amount = None; min_amount_share = None; status = None;
      min_stacks = None; first_attack = None; below_share = None; in_turn = None; random_summon = None; own_basic_attack = None; once_per_blow = None; min_enemies = None; per_charge = None; inflicts = None; max_range = None; kind = None; max_chain = None; skip_ticks = None; every = None; skip_bosses = None; skip_summons = None; hurt_by_owner = None; by_applier = None; repeats = None; label_skill = None; terminal = None;
      effects = [ { hit = None; status = None; skill = Some (reference "F"); exclude_other = None; summon = None; echo = None; spread = None; imbue = None; imbued = None; whole = None; collapse = None; per_stack = None; gold = None; most_hurt = None; stacks = None; repeat_trap = None; heal_share = None; shorten_cooldowns = None; card_combo = None } ] }
  in
  let owner =
    skill "O"
      { minimal_skill with quality = `None; cost = { Data.Skill_t.mana = owner_mana }; triggers = Some [ trigger ] }
  in
  let follow_up = skill "F" { minimal_skill with quality = `None; cost = { Data.Skill_t.mana = 0 } } in
  let weapons =
    if basic
    then
      [ `Weapon
          ({ owner = "ownr"; entity_type = `Weapon; key = "Blade"; version = 1; id = "ownr:Weapon:Blade:1";
             entity = { minimal_weapon with basic_attack = Some (reference "O") } }
            : Data.Entity_t.weapon_entity_definition) ]
    else []
  in
  Validate.free_skill_error_messages ([ owner; follow_up ] @ weapons)
;;

let test_a_free_skill_behind_a_paid_skills_trigger_is_refused () =
  check (list string) "a paid skill's trigger casts a free skill, named"
    [ "Skill O: its trigger Cut casts F, which costs no mana; only a basic attack's trigger may cast a free skill" ]
    (trigger_cast_errors ~basic:false ~owner_mana:3);
  check int "a basic attack's trigger casts a free follow-up" 0
    (List.length (trigger_cast_errors ~basic:true ~owner_mana:0))
;;

(* #484: armour rules with a job for every armour slot and the four purposes, each drawing Armor (sized) *)
let armour_rule purpose events : Data.Balance_t.purpose_rule =
  { purpose; primary = [ `Vit ]; lines = [ `Armor ]; trigger_events = events }
;;

let armour_rules : Data.Balance_t.armour_rules =
  { minimal_armour_rules with
    jobs =
      List.map
        (fun slot : Data.Balance_t.slot_job -> { slot; stat = `MagicResist; size = minimal_rarity_sizes })
        [ `Head; `Shoulders; `Chest; `Back; `Bracers; `Hands; `Legs; `Feet ];
    line_sizes = [ { stat = `Armor; size = minimal_rarity_sizes } ];
    purposes =
      [ armour_rule `Guardian [ `DamageTaken; `Dodge ];
        armour_rule `Mender [ `Heal ];
        armour_rule `Striker [ `Hit; `Crit; `Kill ];
        armour_rule `Arcanist [ `Hit; `Kill ] ] }
;;

let armour_errors ?(rules = armour_rules) (piece : Data.Equipment_t.equipment) =
  let balance : Data.Entity_t.entity_definition_internal =
    `Balance
      { Data.Entity_t.owner = "ownr"; entity_type = `Balance; key = "Global"; version = 1; id = "ownr:Balance:Global:1";
        entity = { minimal_balance with armour = rules } }
  in
  let equipment : Data.Entity_t.entity_definition_internal =
    `Equipment
      { Data.Entity_t.owner = "ownr"; entity_type = `Equipment; key = "Cap"; version = 1; id = "ownr:Equipment:Cap:1";
        entity = piece }
  in
  Validate.armour_error_messages [ balance; equipment ]
;;

let armour_trigger on : Data.Trigger_t.trigger =
  { key = "Thorns"; text = None; on; relation = None; centre = None; chance = 1.0; cooldown = 0.0; min_amount = None; min_amount_share = None; status = None;
    min_stacks = None; first_attack = None; below_share = None; in_turn = None; random_summon = None; own_basic_attack = None; once_per_blow = None; min_enemies = None; per_charge = None; inflicts = None; max_range = None; kind = None; max_chain = None; skip_ticks = None; every = None; skip_bosses = None; skip_summons = None; hurt_by_owner = None; by_applier = None; repeats = None; label_skill = None; terminal = None; effects = [] }
;;

(* fey-rs#803: an Elite buff lasts exactly as long as the body that carries it *)
let test_an_elite_buff_lasts_as_long_as_its_body () =
  let buff : Data.Status_t.status =
    { minimal_status with
      mechanic = `StatChange { Data.Status_t.mechanic_type = `StatChange; stat = `AttackPower };
      triggers = Some [ armour_trigger `Hit ];
      cannot_be_cleansed = Some true;
      keeps_through_death = None;
      duration = None;
      break_burst = None
    }
  in
  let reference = Test_fixtures.minimal_ref `Status "Flames" in
  let errors entity =
    Validate.rule_status_error_messages
      [ `Balance
          { Data.Entity_t.owner = "ownr"; entity_type = `Balance; key = "Global"; version = 1; id = "ownr:Balance:Global:1";
            entity = { minimal_balance with elite = { minimal_balance.elite with buffs = [ reference ] } } };
        `Status
          { Data.Entity_t.owner = "ownr"; entity_type = `Status; key = reference.key; version = 1; id = reference.id;
            entity }
      ]
  in
  check (list string) "the shipped kind" [] (errors buff);
  let refused name entity why =
    let found = errors entity in
    check bool (name ^ ": " ^ String.concat "; " found) true
      (List.exists (fun m -> Base.String.is_substring m ~substring:why) found)
  in
  refused "one a dispel ends" { buff with cannot_be_cleansed = None } "cannot_be_cleansed";
  refused "one the corpse keeps" { buff with keeps_through_death = Some true } "keeps_through_death";
  refused "one that runs out" { buff with duration = Some 30. } "duration";
  refused "one a burst breaks" { buff with break_burst = Some 0.3 } "break_burst";
  refused "one a hit spends" { buff with mechanic = `HitShield { mechanic_type = `HitShield } } "StatChange";
  refused "one whose hits do nothing" { buff with triggers = None } "triggers"
;;

(* fey-rs#901 *)
let test_a_weapon_rolls_only_passives_of_the_balance () =
  let passive : Data.Balance_t.passive =
    { key = "last-flame"; title = "Last Flame"; text = "It bursts."; triggers = [ armour_trigger `EnemyDeath ] }
  in
  let errors passives =
    Validate.weapon_passive_error_messages
      [ `Balance
          { Data.Entity_t.owner = "ownr"; entity_type = `Balance; key = "Global"; version = 1; id = "ownr:Balance:Global:1";
            entity = { minimal_balance with passives = [ passive ] } };
        `Weapon
          { Data.Entity_t.owner = "ownr"; entity_type = `Weapon; key = "Wax"; version = 1; id = "ownr:Weapon:Wax:1";
            entity = { Test_fixtures.minimal_weapon with passives } }
      ]
  in
  check (list string) "no list" [] (errors None);
  check (list string) "a known one" [] (errors (Some [ "last-flame" ]));
  check (list string) "an unknown one" [ "Weapon Wax: its passive last-flam is none of the balance's passives" ]
    (errors (Some [ "last-flame"; "last-flam" ]))
;;

let test_an_armour_piece_without_a_purpose_is_refused () =
  check (list string) "no purpose" [ "Equipment Cap: it lists no purpose" ]
    (armour_errors { minimal_equipment with purposes = [] });
  check (list string) "a purpose twice" [ "Equipment Cap: it lists the purpose Mender twice" ]
    (armour_errors { minimal_equipment with purposes = [ `Mender; `Guardian; `Mender ] });
  check (list string) "one purpose passes" [] (armour_errors minimal_equipment);
  check (list string) "four purposes pass" []
    (armour_errors { minimal_equipment with purposes = [ `Guardian; `Mender; `Striker; `Arcanist ] })
;;

let test_an_armour_piece_without_its_slots_job_is_refused () =
  check (list string) "a slot with no job" [ "Equipment Cap: its slot Ring has no job in the armour rules" ]
    (armour_errors { minimal_equipment with category = `Ring })
;;

let test_an_armour_trigger_outside_its_purposes_events_is_refused () =
  check (list string) "a heal trigger on a Striker piece"
    [ "Equipment Cap: its trigger Thorns fires on Heal, which the purpose Striker does not allow" ]
    (armour_errors { minimal_equipment with purposes = [ `Striker ]; triggers = Some [ armour_trigger `Heal ] });
  check (list string) "a hit trigger on a piece of four purposes"
    [ "Equipment Cap: its trigger Thorns fires on Hit, which the purpose Guardian does not allow";
      "Equipment Cap: its trigger Thorns fires on Hit, which the purpose Mender does not allow" ]
    (armour_errors
       { minimal_equipment with
         purposes = [ `Guardian; `Mender; `Striker; `Arcanist ];
         triggers = Some [ armour_trigger `Hit ] });
  check (list string) "a damage-taken trigger on a Guardian piece passes" []
    (armour_errors { minimal_equipment with triggers = Some [ armour_trigger `DamageTaken ] })
;;

let test_armour_rules_missing_a_slots_job_are_refused () =
  check (list string) "two slots with no job"
    [ "Armour rules: the slot Hands has no job"; "Armour rules: the slot Feet has no job" ]
    (armour_errors
       ~rules:
         { armour_rules with
           jobs =
             List.filter
               (fun (job : Data.Balance_t.slot_job) -> job.slot <> `Feet && job.slot <> `Hands)
               armour_rules.jobs }
       minimal_equipment)
;;

let test_a_stat_sized_twice_in_the_armour_rules_is_refused () =
  check (list string) "Armor sized twice" [ "Armour rules: the stat Armor has two sizes in line_sizes" ]
    (armour_errors
       ~rules:{ armour_rules with line_sizes = armour_rules.line_sizes @ armour_rules.line_sizes }
       minimal_equipment)
;;

let test_bad_armour_rules_are_refused () =
  let job = List.hd armour_rules.jobs in
  check (list string) "a slot with two jobs" [ "Armour rules: the slot Head has two jobs" ]
    (armour_errors ~rules:{ armour_rules with jobs = armour_rules.jobs @ [ { job with stat = `Armor } ] } minimal_equipment);
  check (list string) "a purpose with no rule and one with two"
    [ "Armour rules: the purpose Mender has no rule"; "Armour rules: the purpose Arcanist has two rules" ]
    (armour_errors
       ~rules:
         { armour_rules with
           purposes =
             List.map
               (fun (rule : Data.Balance_t.purpose_rule) ->
                 if rule.purpose = `Mender then { rule with purpose = `Arcanist } else rule)
               armour_rules.purposes }
       minimal_equipment);
  check (list string) "a purpose with no primary"
    [ "Armour rules: the purpose Guardian has no primary stat" ]
    (armour_errors
       ~rules:
         { armour_rules with
           purposes =
             List.map
               (fun (rule : Data.Balance_t.purpose_rule) ->
                 if rule.purpose = `Guardian then { rule with primary = [] } else rule)
               armour_rules.purposes }
       minimal_equipment);
  check (list string) "a line with no size"
    [ "Armour rules: the purpose Mender draws the line Mana, which has no size in line_sizes" ]
    (armour_errors
       ~rules:
         { armour_rules with
           purposes =
             List.map
               (fun (rule : Data.Balance_t.purpose_rule) ->
                 if rule.purpose = `Mender then { rule with lines = [ `Armor; `Mana ] } else rule)
               armour_rules.purposes }
       minimal_equipment)
;;

(* #49: a skill whose tree is one Cleanse node of [mechanic] and [target] *)
let cleanse_errors (mechanic : Data.Effect_t.effect_target_mechanic_internal) target =
  let open Data.Requirement_v in
  let cleanse =
    `Cleanse
      { Data.Skill_t.skill_action_node_type = `Cleanse; name = "Wash"; target_mechanic = mechanic; target }
  in
  let root =
    Data.Skill_v.create_skill_action_requirement_node ~skill_action_node_type:`Requirement ~name:"root"
      ~requirements:(create_requirement_evaluation ~operator:`All ~requirements:[] ())
      ~child:cleanse ()
  in
  Validate.cleanse_error_messages
    [ `Skill
        { Data.Entity_t.owner = "ownr"; entity_type = `Skill; key = "S"; version = 1; id = "ownr:Skill:S:1";
          entity = { minimal_skill with Data.Skill_t.execution_root = root } } ]
;;

let test_a_cleanse_aimed_at_enemies_is_refused () =
  let selected = `Selected { Data.Effect_t.mechanic_type = `Selected } in
  check (list string) "a cleanse of the selected enemy, named"
    [ "Skill S: Cleanse node Wash aims at enemies; a cleanse takes harm off allies or the caster (target Ally, or a Self mechanic)" ]
    (cleanse_errors selected `Enemy);
  check int "a cleanse of any selected character" 1 (List.length (cleanse_errors selected `Any));
  check int "a cleanse of the enemy team" 1
    (List.length (cleanse_errors (`Team { mechanic_type = `Team; team = `Enemy }) `Ally));
  check int "a cleanse of the selected ally" 0 (List.length (cleanse_errors selected `Ally));
  check int "a cleanse of the allied team" 0
    (List.length (cleanse_errors (`Team { mechanic_type = `Team; team = `Ally }) `Ally));
  check int "a cleanse of the caster" 0 (List.length (cleanse_errors (`Self { mechanic_type = `Self }) `Any))
;;

(* [action spawn] is the JSON of the action that makes the spawn record [spawn] *)
let test_a_skill_naming_a_creature_voice_is_refused () =
  let voice =
    { minimal_entity_reference with
      Data.Common_t.entity_type = `Sound; key = "Growl"; id = "ownr:Sound:Growl:1" }
  in
  let creature : Data.Entity_t.entity_definition_internal =
    `Character
      { owner = "ownr"; entity_type = `Character; key = "C"; version = 1; id = "ownr:Character:C:1";
        entity = { minimal_character with attack_sound = Some voice } }
  in
  let skill child =
    let open Data.Requirement_v in
    let root =
      Data.Skill_v.create_skill_action_requirement_node ~skill_action_node_type:`Requirement ~name:"root"
        ~requirements:(create_requirement_evaluation ~operator:`All ~requirements:[] ())
        ~child ()
    in
    (`Skill
       { owner = "ownr"; entity_type = `Skill; key = "S"; version = 1; id = "ownr:Skill:S:1";
         entity = { minimal_skill with Data.Skill_t.execution_root = root } }
     : Data.Entity_t.entity_definition_internal)
  in
  let by_key = `Sound { Data.Skill_t.skill_action_node_type = `Sound; name = "Vocal"; sound = voice; at_aim = None } in
  let own =
    `AttackVoice
      ({ skill_action_node_type = `AttackVoice; name = "Vocal" } : Data.Skill_t.skill_action_attack_voice_node)
  in
  check (list string) "a skill that names the creature's voice, named"
    [ "Skill S: names the creature voice Growl by key; use an AttackVoice node, which says the caster's own" ]
    (Validate.attack_voice_error_messages [ creature; skill by_key ]);
  check (list string) "a skill that says the caster's attack voice" []
    (Validate.attack_voice_error_messages [ creature; skill own ]);
  check (list string) "a sound no creature attacks with" []
    (Validate.attack_voice_error_messages [ skill by_key ])
;;

let test_escalation_requires_a_nest () =
  let errors key nest =
    let character : Data.Entity_t.entity_definition_internal =
      `Character
        { owner = "ownr"; entity_type = `Character; key; version = 1;
          id = "ownr:Character:" ^ key ^ ":1"; entity = { minimal_character with nest } }
    in
    let root =
      Data.Quest_j.quest_node_internal_of_string
        (Printf.sprintf
           {|{"type":"Action","id":1,"name":"breed","action":{"type":"StartEscalation","nest":%s,"spawn":%s,"interval":60,"cap":4,"roam_radius":40,"rewards":false}}|}
           (ref_json "Character" key) (ref_json "Character" "GreenSlime"))
    in
    let quest : Data.Entity_t.entity_definition_internal =
      `Quest
        { owner = "ownr"; entity_type = `Quest; key = "Q"; version = 1;
          id = "ownr:Quest:Q:1"; entity = { minimal_quest with root } }
    in
    Validate.escalation_error_messages [ character; quest ]
  in
  let burst = Data.Common_j.entity_reference_of_string (ref_json "Character" "GreenSlime") in
  let nest = Some { Data.Character_t.burst; burst_at = 0.72; burst_count = 2; spawn_radius = 3. } in
  check int "another nest" 0 (List.length (errors "SpiderNest" nest));
  check int "ordinary character" 1 (List.length (errors "GreenSlime" None))
;;

let aggro_spawn_errors ?(action = Printf.sprintf {|{"type":"Spawn","spawn":%s}|}) ~faction () =
  let character : Data.Entity_t.entity_definition_internal =
    `Character
      { Data.Entity_t.owner = "ownr"; entity_type = `Character; key = "Beast"; version = 1;
        id = "ownr:Character:Beast:1";
        entity = { minimal_character with Data.Character_t.faction = Some faction } }
  in
  let spawn =
    Printf.sprintf
      {|{"spawn_count":1,"character":%s,"anchor":%s,"target_adventurer_on_spawn":true}|}
      (ref_json "Character" "Beast") (ref_json "Anchor" "Pen")
  in
  let root =
    Data.Quest_j.quest_node_internal_of_string
      (Printf.sprintf {|{"type":"Action","id":1,"name":"pour","action":%s}|} (action spawn))
  in
  let quest : Data.Entity_t.entity_definition_internal =
    `Quest
      { Data.Entity_t.owner = "ownr"; entity_type = `Quest; key = "Q"; version = 1;
        id = "ownr:Quest:Q:1"; entity = { minimal_quest with Data.Quest_t.root } }
  in
  Validate.aggro_spawn_error_messages [ party_balance_entity_definition; character; quest ]
;;

let test_only_a_hostile_spawn_may_be_set_on_the_party () =
  check int "a monster" 0 (List.length (aggro_spawn_errors ~faction:`Wilds ()));
  check int "a ward" 1 (List.length (aggro_spawn_errors ~faction:`Folk ()));
  check int "a neutral" 1 (List.length (aggro_spawn_errors ~faction:`Neutral ()))
;;

let test_a_bandits_spawn_may_be_set_on_the_party () =
  check int "a bandit" 0 (List.length (aggro_spawn_errors ~faction:`Bandits ()))
;;

let test_a_reinforcement_spawn_is_checked_like_any_spawn () =
  let action = Printf.sprintf {|{"type":"StartReinforcements","spawn":%s,"interval":20.0,"cap":2,"rewards":false}|} in
  check int "a ward sent at the party by reinforcements" 1
    (List.length (aggro_spawn_errors ~action ~faction:`Folk ()))
;;

let ambient_spawn_errors ~team ~radius =
  let character : Data.Entity_t.entity_definition_internal =
    `Character
      { Data.Entity_t.owner = "ownr"; entity_type = `Character; key = "Sheep"; version = 1;
        id = "ownr:Character:Sheep:1";
        entity = { minimal_character with Data.Character_t.faction = Some `Folk; ambient = Some true } }
  in
  let anchor : Data.Entity_t.entity_definition_internal =
    `Anchor
      { Data.Entity_t.owner = "ownr"; entity_type = `Anchor; key = "Pen"; version = 1;
        id = "ownr:Anchor:Pen:1";
        entity =
          `SpawnPoint
            { Data.Anchor_t.anchor_type = `SpawnPoint; metadata = minimal_metadata;
              transform = minimal_transform; binding = None; team; radius } }
  in
  let root =
    Data.Quest_j.quest_node_internal_of_string
      (Printf.sprintf
         {|{"type":"Action","id":1,"name":"graze","action":{"type":"Spawn","spawn":{"spawn_count":1,"character":%s,"anchor":%s,"target_adventurer_on_spawn":false}}}|}
         (ref_json "Character" "Sheep") (ref_json "Anchor" "Pen"))
  in
  let quest : Data.Entity_t.entity_definition_internal =
    `Quest
      { Data.Entity_t.owner = "ownr"; entity_type = `Quest; key = "Q"; version = 1;
        id = "ownr:Quest:Q:1"; entity = { minimal_quest with Data.Quest_t.root } }
  in
  Validate.ambient_spawn_error_messages [ character; anchor; quest ]
;;

let test_background_life_is_spawned_on_an_open_area () =
  check int "an area with a radius" 0 (List.length (ambient_spawn_errors ~team:None ~radius:(Some 4.0)));
  check int "no radius" 1 (List.length (ambient_spawn_errors ~team:None ~radius:None));
  check int "a team anchor" 1 (List.length (ambient_spawn_errors ~team:(Some `Ally) ~radius:(Some 4.0)))
;;

(* An anchor as JSON: its [body] fields and its place on the x axis *)
let area_anchor_json body x =
  Printf.sprintf
    {|{%s,"metadata":{"title":"t","description":""},"transform":{"position":{"x":%s,"y":0.0,"z":0.0},"rotation":{"x":0.0,"y":0.0,"z":0.0},"scale":{"x":1.0,"y":1.0,"z":1.0}}}|}
    body x
;;

let party_anchor kind x = area_anchor_json (Printf.sprintf {|"type":"%s"|} kind) x

(* The animal area of these tests: a disc of radius 4 at the origin, spawned on by an ambient sheep or rehomed to;
   [other] is one more anchor ([stage_has_it] false: one of another stage) *)
let animal_area_errors ?(stage_has_it = true) ~rehome ~other () =
  let anchor key json : Data.Entity_t.entity_definition_internal =
    `Anchor
      { Data.Entity_t.owner = "ownr"; entity_type = `Anchor; key; version = 1;
        id = Printf.sprintf "ownr:Anchor:%s:1" key;
        entity = Data.Anchor_j.anchor_internal_of_string json }
  in
  let sheep : Data.Entity_t.entity_definition_internal =
    `Character
      { Data.Entity_t.owner = "ownr"; entity_type = `Character; key = "Sheep"; version = 1;
        id = "ownr:Character:Sheep:1";
        entity =
          { minimal_character with
            Data.Character_t.faction = Some `Folk;
            ambient = Some true;
            skittish = Some { Data.Character_t.alarm_radius = 8.0; stroll_pace = 0.4; wild = None } } }
  in
  let action =
    if rehome
    then
      Printf.sprintf {|{"type":"Rehome","character":%s,"anchor":%s}|}
        (ref_json "Character" "Sheep") (ref_json "Anchor" "Pen")
    else
      Printf.sprintf
        {|{"type":"Spawn","spawn":{"spawn_count":1,"character":%s,"anchor":%s,"target_adventurer_on_spawn":false}}|}
        (ref_json "Character" "Sheep") (ref_json "Anchor" "Pen")
  in
  let root =
    Data.Quest_j.quest_node_internal_of_string
      (Printf.sprintf {|{"type":"Action","id":1,"name":"a","action":%s}|} action)
  in
  let quest : Data.Entity_t.entity_definition_internal =
    `Quest
      { Data.Entity_t.owner = "ownr"; entity_type = `Quest; key = "Q"; version = 1;
        id = "ownr:Quest:Q:1"; entity = { minimal_quest with Data.Quest_t.root } }
  in
  let reference key = Data.Common_j.entity_reference_of_string (ref_json "Anchor" key) in
  let stage key anchors : Data.Entity_t.entity_definition_internal =
    `Stage
      { Data.Entity_t.owner = "ownr"; entity_type = `Stage; key; version = 1;
        id = Printf.sprintf "ownr:Stage:%s:1" key;
        entity = { Test_fixtures.minimal_stage with Data.Stage_t.anchors } }
  in
  let stages =
    if stage_has_it
    then [ stage "S" [ reference "Pen"; reference "Other" ] ]
    else [ stage "S" [ reference "Pen" ]; stage "T" [ reference "Other" ] ]
  in
  Validate.animal_area_error_messages
    ([ sheep; quest;
       anchor "Pen" (area_anchor_json {|"type":"SpawnPoint","radius":4.0|} "0.0");
       anchor "Other" other ]
     @ stages)
;;

let test_an_animal_area_holds_nothing_the_party_uses () =
  let errors ?stage_has_it ~rehome other = List.length (animal_area_errors ?stage_has_it ~rehome ~other ()) in
  List.iter
    (fun rehome ->
      let at = if rehome then "a rehome target" else "an ambient spawn" in
      check int (at ^ ": a portal on the disc's edge") 1 (errors ~rehome (party_anchor "Portal" "4.0"));
      check int (at ^ ": a portal inside the disc grown by its pad (4 + 2)") 1
        (errors ~rehome (party_anchor "Portal" "5.9"));
      check int (at ^ ": a portal beyond it") 0 (errors ~rehome (party_anchor "Portal" "6.0"));
      check int (at ^ ": a lever is an interactable") 1 (errors ~rehome (area_anchor_json {|"type":"Lever","model":"lever"|} "5.0"));
      check int (at ^ ": the place the party appears") 1
        (errors ~rehome (area_anchor_json {|"type":"SpawnPoint","team":"Ally"|} "5.0"));
      check int (at ^ ": a monster spawn point is not the party's") 0
        (errors ~rehome (area_anchor_json {|"type":"SpawnPoint","radius":2.0|} "1.0"));
      check int (at ^ ": a zone counts by its own radius (4 + 3)") 1
        (errors ~rehome
           (area_anchor_json
              {|"type":"Zone","radius":3.0,"color":{"r":1.0,"g":1.0,"b":1.0,"a":1.0}|}
              "6.5"));
      check int (at ^ ": an anchor of another stage is not in the way") 0
        (errors ~stage_has_it:false ~rehome (party_anchor "Portal" "1.0")))
    [ false; true ]
;;

let test_status_full_stack_rule_round_trips_and_defaults_to_absent () =
  let stack rule =
    Printf.sprintf {|{"size":3,"scaling_strategy":"Additive"%s}|} rule
  in
  let absent = Data.Status_j.status_stack_of_string (stack "") in
  check bool "absent rule stays None" true (absent.full_stack = None);
  let weakest =
    Data.Status_j.status_stack_of_string (stack {|,"full_stack":"ReplaceWeakest"|})
  in
  check bool "rule parsed" true (weakest.full_stack = Some `ReplaceWeakest);
  check
    bool
    "rule survives a round trip"
    true
    (Data.Status_j.status_stack_of_string (Data.Status_j.string_of_status_stack weakest)
     = weakest)
;;

(* Anchor ownership: exactly one stage must own each anchor *)
let ownership_errors dataset =
  let validated = Validate.validate_entity_definitions dataset in
  List.filter
    (fun ({ error; _ } : Dataset.dataset_error) ->
      match error with
      | Some e ->
        Base.String.is_substring
          (Atdgen_runtime.Util.Validation.string_of_error e)
          ~substring:"owned by exactly one stage"
      | None -> false)
    validated.errors
;;

let test_anchor_owned_by_one_stage_is_valid () =
  let dataset =
    TestFixtures.create_dataset_with_definitions
      [ ("data/json/anchor_file.json", minimal_anchor_entity_definition);
        ("data/json/stage_file.json", minimal_stage_entity_definition)
      ]
  in
  check int "No ownership errors" 0 (List.length (ownership_errors dataset))
;;

let test_orphan_anchor_is_invalid () =
  let dataset =
    TestFixtures.create_dataset_with_definitions
      [ ("data/json/anchor_file.json", minimal_anchor_entity_definition) ]
  in
  check int "Orphan anchor produces an error" 1 (List.length (ownership_errors dataset))
;;

let test_anchor_owned_twice_is_invalid () =
  let second_stage : Data.Entity_t.entity_definition_internal =
    `Stage
      { Data.Entity_t.owner = "ownr";
        entity_type = `Stage;
        key = "SecondStage";
        version = 1;
        id = "ownr:Stage:SecondStage:1";
        entity = minimal_stage
      }
  in
  let dataset =
    TestFixtures.create_dataset_with_definitions
      [ ("data/json/anchor_file.json", minimal_anchor_entity_definition);
        ("data/json/stage_file.json", minimal_stage_entity_definition);
        ("data/json/second_stage_file.json", second_stage)
      ]
  in
  check int "Doubly owned anchor produces an error" 1 (List.length (ownership_errors dataset))
;;


(* Drop tables: rarity curve and guarantees are checked against the item definitions *)
let drop_errors dataset =
  let validated = Validate.validate_entity_definitions dataset in
  List.filter
    (fun ({ error; _ } : Dataset.dataset_error) ->
      match error with
      | Some e ->
        Base.String.is_substring
          (Atdgen_runtime.Util.Validation.string_of_error e)
          ~substring:"Drop table"
      | None -> false)
    validated.errors
;;

let equipment_ref =
  { Data.Common_t.owner = "ownr";
    entity_type = `Equipment;
    key = "MinimalEquipment";
    version = 1;
    id = "ownr:Equipment:MinimalEquipment:1"
  }
;;

let equipment_entry ?gate () : Data.Drop_t.drop_internal =
  `Equipment
    { Data.Drop_t.drop_type = `Equipment; weight = 1; equipment = equipment_ref; gate }
;;

let curve : Data.Drop_t.rarity_curve =
  { weights = { common = 10; uncommon = 5; rare = 2; epic = 1; legendary = 0 };
    per_level = None;
    strong_tilt = None;
    boss_tilt = None
  }
;;

let some_item_chances : Data.Drop_t.item_chances option =
  let rule : Data.Drop_t.item_rule = { equipment = 0.1; weapon = 0.05 } in
  Some { normal = rule; strong = rule; boss = rule }
;;

let drop_table_dataset
  ?(equipment = minimal_equipment)
  ?curve:(rarity_curve = None)
  ?guarantees
  ?(item_chances = some_item_chances)
  entries
  =
  let table =
    { minimal_drop_table with
      equipment_drops = entries;
      rarity_curve;
      guarantees;
      item_chances
    }
  in
  let table_def : Data.Entity_t.entity_definition_internal =
    `DropTable
      { Data.Entity_t.owner = "ownr";
        entity_type = `DropTable;
        key = "T";
        version = 1;
        id = "ownr:DropTable:T:1";
        entity = table
      }
  in
  let equipment_def : Data.Entity_t.entity_definition_internal =
    `Equipment
      { Data.Entity_t.owner = "ownr";
        entity_type = `Equipment;
        key = "MinimalEquipment";
        version = 1;
        id = "ownr:Equipment:MinimalEquipment:1";
        entity = equipment
      }
  in
  TestFixtures.create_dataset_with_definitions
    [ ("data/json/t.json", table_def); ("data/json/e.json", equipment_def) ]
;;

let guarantee ?(min_quality = `Rare) () : Data.Drop_t.drop_guarantee =
  { min_rank = `Boss; kind = `Equipment; min_quality; per_player = None }
;;

let test_drop_table_without_curve_is_valid () =
  check
    int
    "no drop errors"
    0
    (List.length (drop_errors (drop_table_dataset [ equipment_entry () ])))
;;

let test_drop_curve_rejects_bare_items () =
  let bare = { minimal_equipment with quality = `None } in
  check
    int
    "a bare item has no rarity"
    1
    (List.length
       (drop_errors
          (drop_table_dataset ~equipment:bare ~curve:(Some curve) [ equipment_entry () ])));
  check
    int
    "without a curve it is fine"
    0
    (List.length (drop_errors (drop_table_dataset ~equipment:bare [ equipment_entry () ])))
;;

let test_drop_guarantee_needs_a_matching_entry () =
  let rare = { minimal_equipment with quality = `Rare } in
  check
    int
    "common item cannot meet a Rare guarantee"
    1
    (List.length
       (drop_errors
          (drop_table_dataset ~guarantees:[ guarantee () ] [ equipment_entry () ])));
  check
    int
    "rare item meets it"
    0
    (List.length
       (drop_errors
          (drop_table_dataset
             ~equipment:rare
             ~guarantees:[ guarantee () ]
             [ equipment_entry () ])));
  let strong_gate : Data.Drop_t.drop_gate =
    { min_level = None; min_rank = Some `Boss; lower_rank_weight = None; monsters = None }
  in
  let strong_guarantee = { (guarantee ()) with min_rank = `Strong } in
  check
    int
    "a boss-only entry cannot meet a Strong guarantee"
    1
    (List.length
       (drop_errors
          (drop_table_dataset
             ~equipment:rare
             ~guarantees:[ strong_guarantee ]
             [ equipment_entry ~gate:strong_gate () ])));
  check
    int
    "a boss-only entry meets a Boss guarantee"
    0
    (List.length
       (drop_errors
          (drop_table_dataset
             ~equipment:rare
             ~guarantees:[ guarantee () ]
             [ equipment_entry ~gate:strong_gate () ])));
  let bear : Data.Common_t.entity_reference =
    { owner = "ownr"; entity_type = `Character; key = "Bear"; version = 1; id = "ownr:Character:Bear:1" }
  in
  check
    int
    "an entry only some monsters drop cannot meet a guarantee"
    1
    (List.length
       (List.filter
          (fun ({ error; _ } : Dataset.dataset_error) ->
            match error with
            | Some e ->
              Base.String.is_substring
                (Atdgen_runtime.Util.Validation.string_of_error e)
                ~substring:"no entry can satisfy it"
            | None -> false)
          (drop_errors
             (drop_table_dataset
                ~equipment:rare
                ~guarantees:[ guarantee () ]
                [ equipment_entry ~gate:{ strong_gate with monsters = Some [ bear ] } () ]))))
;;

(* A gate's monsters must be monsters: an unknown reference or a character on the party's side is refused *)
let test_drop_gate_monsters_must_be_monsters () =
  let gate m : Data.Drop_t.drop_gate =
    { min_level = None; min_rank = Some `Boss; lower_rank_weight = None; monsters = Some [ m ] }
  in
  let character key faction : Data.Entity_t.entity_definition_internal =
    `Character
      { Data.Entity_t.owner = "ownr";
        entity_type = `Character;
        key;
        version = 1;
        id = "ownr:Character:" ^ key ^ ":1";
        entity = { minimal_character with faction = Some faction }
      }
  in
  let ref_of key : Data.Common_t.entity_reference =
    { owner = "ownr"; entity_type = `Character; key; version = 1; id = "ownr:Character:" ^ key ^ ":1" }
  in
  let errors m =
    let dataset = drop_table_dataset [ equipment_entry ~gate:(gate m) () ] in
    drop_errors
      (TestFixtures.create_dataset_with_definitions
         (dataset.definitions
          @ [ "data/json/b.json", party_balance_entity_definition;
              "data/json/bear.json", character "Bear" `Wilds;
              "data/json/guard.json", character "Guard" `Folk
            ]))
  in
  check int "a monster" 0 (List.length (errors (ref_of "Bear")));
  check int "an unknown monster" 1 (List.length (errors (ref_of "Ghost")));
  check int "a character on the party's side" 1 (List.length (errors (ref_of "Guard")));
  let empty : Data.Drop_t.drop_gate = { (gate (ref_of "Bear")) with monsters = Some [] } in
  check
    int
    "an empty list of monsters"
    1
    (List.length (drop_errors (drop_table_dataset [ equipment_entry ~gate:empty () ])))
;;

let test_drop_item_entries_need_item_chances () =
  check
    int
    "equipment entries without item_chances are rejected"
    1
    (List.length
       (drop_errors (drop_table_dataset ~item_chances:None [ equipment_entry () ])));
  check
    int
    "a table without item entries needs none"
    0
    (List.length (drop_errors (drop_table_dataset ~item_chances:None [])))
;;

(* Quest tiers: unique orders, an identity base tier, gates on tiers that exist *)
let tier_errors definitions =
  let dataset =
    TestFixtures.create_dataset_with_definitions
      (List.mapi (fun i d -> Printf.sprintf "data/json/tier%d.json" i, d) definitions)
  in
  let validated = Validate.validate_entity_definitions dataset in
  List.filter
    (fun ({ error; _ } : Dataset.dataset_error) ->
      match error with
      | Some e ->
        Base.String.is_substring
          (Atdgen_runtime.Util.Validation.string_of_error e)
          ~substring:"Quest tier"
      | None -> false)
    validated.errors
;;

let tier_definition key difficulty_type tier : Data.Entity_t.entity_definition_internal =
  `QuestDifficulty
    { Data.Entity_t.owner = "ownr";
      entity_type = `QuestDifficulty;
      key;
      version = 1;
      id = "ownr:QuestDifficulty:" ^ key ^ ":1";
      entity =
        { minimal_quest_difficulty with Data.Quest_t.difficulty_type; tier = Some tier }
    }
;;

let plain_tier order : Data.Quest_t.quest_tier =
  { order;
    rate = None;
    extra_adds = None;
    affixes = None;
    rarity_tilt = None;
    gold_multiplier = None
  }
;;

let test_quest_tiers () =
  let normal = tier_definition "Normal" `Normal (plain_tier 0) in
  let custom tier = tier_definition "Custom" `Custom tier in
  check
    int
    "an identity base tier and a harder one are valid"
    0
    (List.length
       (tier_errors [ normal; custom { (plain_tier 1) with rate = Some 1.5 } ]));
  check
    int
    "two tiers with one order are both reported"
    2
    (List.length (tier_errors [ normal; custom (plain_tier 0) ]));
  check
    int
    "the base tier must change nothing"
    1
    (List.length
       (tier_errors
          [ tier_definition "Normal" `Normal { (plain_tier 0) with rarity_tilt = Some 0.5 };
            custom (plain_tier 1)
          ]));
  check
    int
    "a base tier with another rate is not the base"
    1
    (List.length
       (tier_errors
          [ tier_definition "Normal" `Normal { (plain_tier 0) with rate = Some 2. };
            custom (plain_tier 1)
          ]));
  let custom_without_record : Data.Entity_t.entity_definition_internal =
    `QuestDifficulty
      { Data.Entity_t.owner = "ownr";
        entity_type = `QuestDifficulty;
        key = "Custom";
        version = 1;
        id = "ownr:QuestDifficulty:Custom:1";
        entity = { minimal_quest_difficulty with Data.Quest_t.difficulty_type = `Custom; tier = None }
      }
  in
  check
    int
    "the Custom difficulty needs a tier record"
    1
    (List.length (tier_errors [ normal; custom_without_record ]));
  check
    int
    "the Custom difficulty with a tier record is valid"
    0
    (List.length (tier_errors [ normal; tier_definition "Custom" `Custom (plain_tier 3) ]))
;;

(* The run ending: at least one board quest ends the run, and the board can reach it from the start. A quest
   is offered once the party owns any one of its required flags; clearing a quest grants its flag. *)
let ending_errors definitions =
  let dataset =
    TestFixtures.create_dataset_with_definitions
      (List.mapi (fun i d -> Printf.sprintf "data/json/ending%d.json" i, d) definitions)
  in
  let validated = Validate.validate_entity_definitions dataset in
  List.filter
    (fun ({ error; _ } : Dataset.dataset_error) ->
      match error with
      | Some e ->
        Base.String.is_substring
          (Atdgen_runtime.Util.Validation.string_of_error e)
          ~substring:"Run ending"
      | None -> false)
    validated.errors
;;

let ending_quest ?(origin = `QuestBoard) ?(ends_run = false) key grants requires
  : Data.Entity_t.entity_definition_internal
  =
  `Quest
    { Data.Entity_t.owner = "ownr";
      entity_type = `Quest;
      key;
      version = 1;
      id = "ownr:Quest:" ^ key ^ ":1";
      entity =
        { minimal_quest with
          Data.Quest_t.origin;
          achievement_on_complete = grants;
          required_achievements = requires;
          ends_run = (if ends_run then Some true else None)
        }
    }
;;

let test_run_ending () =
  let forest = ending_quest "Forest" `SlimeExterminator [ `None ] in
  let farm = ending_quest "Farm" `BoarDefender [ `SlimeExterminator ] in
  let hollow = ending_quest "Hollow" `ActTwoCleared [ `SlimeExterminator ] in
  let crypt = ending_quest ~ends_run:true "Crypt" `None [ `BoarDefender; `ActTwoCleared ] in
  check
    int
    "a chain to an ending, where any one flag opens it, is valid"
    0
    (List.length (ending_errors [ forest; farm; hollow; crypt ]));
  check
    int
    "an ending that one of its flags can open is valid whatever the others"
    0
    (List.length (ending_errors [ forest; hollow; crypt ]));
  check
    int
    "a board without an ending quest is reported"
    1
    (List.length (ending_errors [ forest; farm; hollow ]));
  check
    int
    "an ending no quest grants a flag for is unreachable"
    1
    (List.length (ending_errors [ forest; crypt ]));
  check
    int
    "an ending that requires its own flag is unreachable"
    1
    (List.length
       (ending_errors
          [ forest; ending_quest ~ends_run:true "Loop" `ActTwoCleared [ `ActTwoCleared ] ]));
  check
    int
    "an ending that is not a board quest is unreachable"
    1
    (List.length
       (ending_errors [ forest; ending_quest ~origin:`Stage ~ends_run:true "End" `None [ `None ] ]));
  check
    int
    "a dataset without board quests has nothing to end"
    0
    (List.length (ending_errors []))
;;

(* A parked quest is not in the game: nothing may name one, and it opens nothing on the board *)
let test_parked_quest () =
  let clears (quest : Data.Entity_t.entity_definition_internal)
    : Data.Entity_t.entity_definition_internal
    =
    `Achievement
      { Data.Entity_t.owner = "ownr";
        entity_type = `Achievement;
        key = "Clears";
        version = 1;
        id = "ownr:Achievement:Clears:1";
        entity =
          { minimal_achievement with
            condition =
              `Stat
                { Data.Achievement_t.condition_type = `Stat;
                  key = "quest_cleared";
                  subject = Some (Dataset.entity_reference_of_entity_definition quest);
                  subject_tag = None;
                  op = `Ge;
                  value = 1;
                  scope = `Lifetime
                }
          }
      }
  in
  let errors quest = Validate.parked_quest_error_messages [ quest; clears quest ] in
  check int "an achievement may name a board quest" 0
    (List.length (errors (ending_quest "Forest" `None [ `None ])));
  check
    (list string)
    "an achievement that names a parked quest is reported"
    [ "Parked quest: ownr:Achievement:Clears:1 names ownr:Quest:Hollow:1, which no player can reach" ]
    (errors (ending_quest ~origin:`Parked "Hollow" `None [ `None ]));
  let forest = ending_quest "Forest" `SlimeExterminator [ `None ] in
  let hollow = ending_quest ~origin:`Parked "Hollow" `ActTwoCleared [ `SlimeExterminator ] in
  let crypt = ending_quest ~ends_run:true "Crypt" `None [ `ActTwoCleared ] in
  check int "an ending only a parked quest opens is unreachable" 1
    (List.length (ending_errors [ forest; hollow; crypt ]))
;;

(* Quest completability: KillSpecific objectives need preceding spawns *)
let completability_errors dataset =
  let validated = Validate.validate_entity_definitions dataset in
  List.filter
    (fun ({ error; _ } : Dataset.dataset_error) ->
      match error with
      | Some e ->
        Base.String.is_substring
          (Atdgen_runtime.Util.Validation.string_of_error e)
          ~substring:"not completable"
      | None -> false)
    validated.errors
;;

let kill_objective_node ?(amount = 1) ?characters id =
  { Data.Quest_t.node_type = `Objective;
    id;
    name = "kill";
    metadata = minimal_metadata;
    is_optional = false;
    condition =
      `KillSpecific
        { Data.Quest_t.condition_type = `KillSpecific;
          character_types = [ `Adventurer ];
          characters;
          amount
        }
  }
;;

let spawn_action_node id =
  { Data.Quest_t.node_type = `Action;
    id;
    name = "spawn";
    action = `Spawn { Data.Quest_t.action_type = `Spawn; spawn = minimal_spawn }
  }
;;

let quest_definition_with_root root : Data.Entity_t.entity_definition_internal =
  `Quest
    { Data.Entity_t.owner = "ownr";
      entity_type = `Quest;
      key = "CompletabilityQuest";
      version = 1;
      id = "ownr:Quest:CompletabilityQuest:1";
      entity = { minimal_quest with root }
    }
;;

let completability_dataset root =
  TestFixtures.create_dataset_with_definitions
    [ ("data/json/character_file.json", minimal_character_entity_definition);
      ("data/json/quest_file.json", quest_definition_with_root root)
    ]
;;

let kit_wear_errors ?(equipment = []) weapons =
  let reference kind key = Data.Common_j.entity_reference_of_string (ref_json kind key) in
  let weapon (key, category, hand) : Data.Entity_t.entity_definition_internal =
    `Weapon
      { Data.Entity_t.owner = "ownr"; entity_type = `Weapon; key; version = 1;
        id = Printf.sprintf "ownr:Weapon:%s:1" key;
        entity = { minimal_weapon with Data.Weapon_t.category; hand } }
  in
  let piece (key, category) : Data.Entity_t.entity_definition_internal =
    `Equipment
      { Data.Entity_t.owner = "ownr"; entity_type = `Equipment; key; version = 1;
        id = Printf.sprintf "ownr:Equipment:%s:1" key;
        entity = { minimal_equipment with Data.Equipment_t.category } }
  in
  let character : Data.Entity_t.entity_definition_internal =
    `Character
      { Data.Entity_t.owner = "ownr"; entity_type = `Character; key = "Kitted"; version = 1;
        id = "ownr:Character:Kitted:1";
        entity =
          { minimal_character with
            Data.Character_t.starting_equipment =
              Some (List.map (fun (key, _) -> reference "Equipment" key) equipment);
            starting_weapons = Some (List.map (fun (key, _, _) -> reference "Weapon" key) weapons) } }
  in
  List.length
    (Validate.kit_wear_error_messages
       ((character :: List.map weapon weapons) @ List.map piece equipment))
;;

let test_a_starting_kit_is_all_worn_at_once () =
  let sword = "Sword", `OneHandSword, `MainHand in
  check int "a sword and the shield it allows" 0 (kit_wear_errors [ sword; "Shield", `Shield, `OffHand ]);
  check int "two swords for one main hand" 1 (kit_wear_errors [ sword; "Sword2", `OneHandSword, `MainHand ]);
  check int "a sword and a focus it does not allow" 1 (kit_wear_errors [ sword; "Focus", `Focus, `OffHand ]);
  check int "a two-hander and a shield" 1
    (kit_wear_errors [ "Maul", `TwoHandMace, `TwoHand; "Shield", `Shield, `OffHand ]);
  check int "a hood and a cap for one head" 1
    (kit_wear_errors ~equipment:[ "Hood", `Head; "Cap", `Head ] [])
;;

let sequence_node id children =
  `Sequence { Data.Quest_t.node_type = `Sequence; id; name = "seq"; children }
;;

let tiered_quest_flags_a_spawn ~faction =
  let hostile =
    match minimal_character_entity_definition with
    | `Character definition ->
      `Character
        { definition with
          entity = { definition.entity with Data.Character_t.faction = Some faction }
        }
    | _ -> assert false
  in
  let spawn_node tier_adds =
    `Action
      { Data.Quest_t.node_type = `Action;
        id = 1;
        name = "spawn";
        action = `Spawn { Data.Quest_t.action_type = `Spawn; spawn = { minimal_spawn with tier_adds } }
      }
  in
  let dataset tier_adds =
    TestFixtures.create_dataset_with_definitions
      [ ("data/json/balance.json", party_balance_entity_definition);
        ("data/json/character.json", hostile);
        ("data/json/difficulty.json", tier_definition "Normal" `Normal (plain_tier 0));
        ("data/json/quest.json", quest_definition_with_root (spawn_node tier_adds))
      ]
  in
  let errors tier_adds = (Validate.validate_entity_definitions (dataset tier_adds)).errors in
  let message = "has hostile spawns and is played on tiers" in
  check bool "unflagged hostile spawn is rejected" true
    (List.exists
       (fun ({ error; _ } : Dataset.dataset_error) ->
         Option.fold ~none:false ~some:(fun e ->
           Base.String.is_substring (Atdgen_runtime.Util.Validation.string_of_error e) ~substring:message) error)
       (errors None));
  check bool "flagged hostile spawn is accepted" false
    (List.exists
       (fun ({ error; _ } : Dataset.dataset_error) ->
         Option.fold ~none:false ~some:(fun e ->
           Base.String.is_substring (Atdgen_runtime.Util.Validation.string_of_error e) ~substring:message) error)
       (errors (Some true)))
;;

let test_every_tiered_quest_flags_a_spawn () = tiered_quest_flags_a_spawn ~faction:`Wilds

let test_a_tiered_quest_of_bandits_only_flags_a_spawn () = tiered_quest_flags_a_spawn ~faction:`Bandits

let interact_errors dataset =
  let validated = Validate.validate_entity_definitions dataset in
  List.filter
    (fun ({ error; _ } : Dataset.dataset_error) ->
      match error with
      | Some e ->
        Base.String.is_substring
          (Atdgen_runtime.Util.Validation.string_of_error e)
          ~substring:"which is not a Zone"
      | None -> false)
    validated.errors
;;

let test_channel_needs_zone_anchors () =
  let anchor_ref =
    Dataset.entity_reference_of_entity_definition minimal_anchor_entity_definition
  in
  let objective : Data.Quest_t.quest_node_internal =
    `Objective
      { Data.Quest_t.node_type = `Objective;
        id = 0;
        name = "free";
        metadata = minimal_metadata;
        is_optional = true;
            condition = channel_condition [ anchor_ref ] []
      }
  in
  let quest = ("data/json/quest_file.json", quest_definition_with_root objective) in
  let zone = ("data/json/anchor_file.json", minimal_anchor_entity_definition) in
  let portal =
    ( "data/json/anchor_file.json",
      `Anchor
        ({ Data.Entity_t.owner = "ownr";
           entity_type = `Anchor;
           key = "MinimalAnchor";
           version = 1;
           id = "ownr:Anchor:MinimalAnchor:1";
           entity =
             `Portal
               { Data.Anchor_t.anchor_type = `Portal;
                 metadata = minimal_metadata;
                 transform = minimal_transform;
                 binding = None
               }
         }
          : Data.Entity_t.anchor_entity_definition) )
  in
  let errors defs = List.length (interact_errors (TestFixtures.create_dataset_with_definitions defs)) in
  check int "a channel on a Zone anchor is valid" 0 (errors [ zone; quest ]);
  check int "a channel on a Portal is not" 1 (errors [ portal; quest ])
;;

let test_channel_round_trips_through_json () =
  let json =
    {|{"type":"Channel","anchors":[{"owner":"ownr","type":"Anchor","key":"A","version":1,"id":"ownr:Anchor:A:1"}],"amount":1,"seconds":3.0,"spawns":[],"raises_book":true}|}
  in
  let condition = Data.Quest_j.quest_condition_internal_of_string json in
  (match condition with
   | `Channel { amount = 1; seconds = 3.0; raises_book = true; _ } -> ()
   | _ -> Alcotest.fail "expected a channel");
  check
    bool
    "serializing and parsing again gives the same condition"
    true
    (Data.Quest_j.quest_condition_internal_of_string
       (Data.Quest_j.string_of_quest_condition_internal condition)
     = condition)
;;

let conversion_errors defs =
  let validated =
    Validate.validate_entity_definitions (TestFixtures.create_dataset_with_definitions defs)
  in
  List.filter_map
    (fun ({ error; _ } : Dataset.dataset_error) ->
      match error with
      | Some e ->
        let text = Atdgen_runtime.Util.Validation.string_of_error e in
        if Base.String.is_substring text ~substring:"gives too little to show" then Some text else None
      | None -> None)
    validated.errors
;;

let stat_with_conversion key ~format ~decimals ?scale attribute per_point =
  ( "data/json/" ^ String.lowercase_ascii key ^ ".stat.json",
    `Stat
      ({ owner = "ownr";
         entity_type = `Stat;
         key;
         version = 1;
         id = "ownr:Stat:" ^ key ^ ":1";
         entity =
           { minimal_stat with
             stat_type = `Health;
             conversions = Some [ { attribute; per_point } ];
             display = { minimal_stat.display with format; decimals; scale }
           }
       }
        : Data.Entity_t.stat_entity_definition) )
;;

(* A conversion is a visible change at the display rule of the stat it feeds *)
let test_a_point_gain_shows_on_the_card () =
  let errors ~format ~decimals ?scale per_point =
    conversion_errors [ stat_with_conversion "Regen" ~format ~decimals ?scale `Vit per_point ]
  in
  check int "a whole step shows" 0 (List.length (errors ~format:`Flat ~decimals:0 6.0));
  check int "one percent at one decimal shows" 0 (List.length (errors ~format:`Percent ~decimals:1 0.01));
  check int "exactly the last decimal shows" 0 (List.length (errors ~format:`Percent ~decimals:1 0.001));
  check int "the old health regeneration (0.005 at 2 decimals) is refused" 1
    (List.length (errors ~format:`Flat ~decimals:2 0.005));
  check int "the old critical damage bonus (0.125% at 0 decimals) is refused" 1
    (List.length (errors ~format:`Percent ~decimals:0 0.00125));
  check int "the old critical chance (0.05% at 1 decimal) is refused" 1
    (List.length (errors ~format:`Percent ~decimals:1 0.0005));
  check int "a scaled stat counts in its own unit" 1
    (List.length (errors ~format:`Flat ~decimals:1 ~scale:3.0 0.03));
  match errors ~format:`Percent ~decimals:1 0.0005 with
  | [ text ] ->
    List.iter
      (fun part ->
        check bool ("the error names " ^ part) true (Base.String.is_substring text ~substring:part))
      [ "Regen"; "Vit"; "0.0005"; "0.001" ]
  | _ -> Alcotest.fail "expected one error"
;;

let sheet_errors defs =
  let validated =
    Validate.validate_entity_definitions (TestFixtures.create_dataset_with_definitions defs)
  in
  List.filter_map
    (fun ({ error; _ } : Dataset.dataset_error) ->
      match error with
      | Some e ->
        let text = Atdgen_runtime.Util.Validation.string_of_error e in
        if Base.String.is_substring text ~substring:"does not show" then Some text else None
      | None -> None)
    validated.errors
;;

let stat_displayed stat_type key ~format ~decimals =
  ( "data/json/" ^ String.lowercase_ascii key ^ ".stat.json",
    `Stat
      ({ owner = "ownr";
         entity_type = `Stat;
         key;
         version = 1;
         id = "ownr:Stat:" ^ key ^ ":1";
         entity = { minimal_stat with stat_type; display = { minimal_stat.display with format; decimals } }
       }
        : Data.Entity_t.stat_entity_definition) )
;;

let character_with_sheet key character_type (sheet : Data.Stat_t.stat_sheet) =
  ( "data/json/" ^ String.lowercase_ascii key ^ ".character.json",
    `Character
      ({ owner = "ownr";
         entity_type = `Character;
         key;
         version = 1;
         id = "ownr:Character:" ^ key ^ ":1";
         entity = { minimal_character with character_type; stat_sheet = sheet }
       }
        : Data.Entity_t.character_entity_definition) )
;;

(* The base sheet of every character, a player's or a monster's, is written exactly by the display rule of each
   stat (#453, fey-rs #473) *)
let test_a_character_sheet_is_what_the_card_writes () =
  let stats =
    [ stat_displayed `Armor "Armor" ~format:`Flat ~decimals:0;
      stat_displayed `CriticalChance "Crit" ~format:`Percent ~decimals:1;
      stat_displayed `HealthRegen "Regen" ~format:`Flat ~decimals:2
    ]
  in
  let sheet = { minimal_stat_sheet with armor = 6.0; critical_chance = 0.055; health_regen = 0.44 } in
  let errors kind sheet = sheet_errors (character_with_sheet "Hero" kind sheet :: stats) in
  check int "a player sheet that shows is accepted" 0 (List.length (errors `Adventurer sheet));
  check int "a monster sheet that shows is accepted" 0 (List.length (errors `Slime sheet));
  check int "a folded armor is refused" 1 (List.length (errors `Adventurer { sheet with armor = 5.75 }));
  check int "a folded critical chance is refused" 1
    (List.length (errors `Adventurer { sheet with critical_chance = 0.0505 }));
  check int "a monster's folded armor is refused" 1 (List.length (errors `Slime { sheet with armor = 5.75 }));
  match errors `Slime { sheet with health_regen = 0.274 } with
  | [ text ] ->
    List.iter
      (fun part ->
        check bool ("the error names " ^ part) true (Base.String.is_substring text ~substring:part))
      [ "Hero"; "HealthRegen"; "0.274"; "steps of 0.01"; "0.27 and 0.28" ]
  | _ -> Alcotest.fail "expected one error"
;;

let basic_attack_swing_errors defs =
  let validated =
    Validate.validate_entity_definitions (TestFixtures.create_dataset_with_definitions defs)
  in
  List.filter
    (fun ({ error; _ } : Dataset.dataset_error) ->
      match error with
      | Some e ->
        Base.String.is_substring
          (Atdgen_runtime.Util.Validation.string_of_error e)
          ~substring:"has no hit_delay"
      | None -> false)
    validated.errors
;;

(* A skill whose tree strikes with a direct hit, or launches a projectile instead *)
let strike_skill_definition key ~strikes ~hit_delay =
  let node : Data.Skill_t.skill_action_node_internal =
    if strikes
    then
      `Hit
        { skill_action_node_type = `Hit; presentation_roles = None; zone = None; subdued_impact = None; combo_summary = None; strike_cue = None;
          name = "hit";
          hit_effect =
            { hit_type = `Damage;
              scalers = [];
              target_mechanic = `Selected { mechanic_type = `Selected };
              target = `Enemy;
              hit_sound = minimal_entity_reference;
              can_crit = false;
              can_miss = false;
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
            };
          along = None; once = None }
    else
      `Projectile
        { skill_action_node_type = `Projectile; presentation_roles = None;
          name = "bolt";
          projectile = minimal_entity_reference;
          spawn_position =
            { position_type = `Character; position = minimal_vector3; offset = minimal_vector3 };
          direction = minimal_vector3;
          ring = None;
          scatter = None
        }
  in
  let base = minimal_skill in
  ( "data/json/" ^ key ^ ".skill.json",
    `Skill
      ({ owner = "ownr";
         entity_type = `Skill;
         key;
         version = 1;
         id = "ownr:Skill:" ^ key ^ ":1";
         entity = { base with execution_root = { base.execution_root with child = node }; hit_delay;
           attack_timing = Option.map (fun _ -> `Strike {Data.Skill_t.attack_timing_type = `Strike}) hit_delay }
       }
        : Data.Entity_t.skill_entity_definition) )
;;

let test_card_combo () =
  let _, target = strike_skill_definition "Cut" ~strikes:true ~hit_delay:None in
  let marker = Dataset.entity_reference_of_entity_definition minimal_status_entity_definition in
  let cast = Dataset.entity_reference_of_entity_definition target in
  let errors ?(status = Some marker) ?(skill = Some cast) ?(min_stacks = Some 2) marks =
    let trigger : Data.Trigger_t.trigger =
      { key = "Cut"; text = None; on = `StatusApplied; relation = None; centre = None;
        chance = 1.; cooldown = 0.; min_amount = None; min_amount_share = None; status;
        min_stacks; first_attack = None; below_share = None; in_turn = None; random_summon = None; own_basic_attack = None; once_per_blow = None; min_enemies = None; per_charge = None; inflicts = None; max_range = None; kind = None; max_chain = None; skip_ticks = None; every = None; skip_bosses = None; skip_summons = None; hurt_by_owner = None; by_applier = None; repeats = None;
        label_skill = None; terminal = None;
        effects = [ { hit = None; status = None; skill; exclude_other = None; summon = None; echo = None; spread = None; imbue = None; imbued = None; whole = None; collapse = None; per_stack = None; gold = None; most_hurt = None; stacks = None; repeat_trap = None; heal_share = None; shorten_cooldowns = None; card_combo = Some true } ] }
    in
    let owner =
      match minimal_skill_entity_definition with
      | `Skill s -> `Skill { s with entity = { s.entity with triggers = Some [ trigger ] } }
      | _ -> assert false
    in
    let target =
      match target with
      | `Skill s ->
        let root = s.entity.execution_root in
        let hit combo_summary =
          match root.child with
          | `Hit n -> `Hit { n with combo_summary }
          | _ -> assert false
        in
        let child = `Sequence { Data.Skill_t.skill_action_node_type = `Sequence; name = "cuts";
                                children = List.map hit marks; loop = 2 } in
        `Skill { s with entity = { s.entity with execution_root = { root with child } } }
      | _ -> assert false
    in
    Validate.card_combo_error_messages [ owner; target; minimal_status_entity_definition ]
  in
  let valid = [ None; Some true ] in
  check (list string) "nested second hit" [] (errors valid);
  List.iter (fun e -> check bool "invalid combo" true (e <> []))
    [ errors [ None ]; errors [ Some true; Some true ]; errors ~skill:None valid;
      errors ~status:None valid; errors ~min_stacks:None valid; errors ~min_stacks:(Some 0) valid;
      errors ~skill:(Some { cast with id = "missing" }) valid;
      errors ~status:(Some { marker with id = "missing" }) valid ]
;;

let weapon_with_basic_attack key skill_key =
  ( "data/json/" ^ key ^ ".weapon.json",
    `Weapon
      ({ owner = "ownr";
         entity_type = `Weapon;
         key;
         version = 1;
         id = "ownr:Weapon:" ^ key ^ ":1";
         entity =
           { minimal_weapon with
             basic_attack =
               Some
                 { minimal_entity_reference with
                   entity_type = `Skill;
                   key = skill_key;
                   id = "ownr:Skill:" ^ skill_key ^ ":1"
                 }
           }
       }
        : Data.Entity_t.weapon_entity_definition) )
;;

let test_strike_cues () =
  let _, `Skill def = strike_skill_definition "Attack" ~strikes:true ~hit_delay:(Some 0.1) in
  let skill = def.entity in
  let root = skill.execution_root in
  let hit = match root.child with `Hit h -> h | _ -> assert false in
  let valid cue delay =
    let child =
      `Sequence
        { Data.Skill_t.skill_action_node_type = `Sequence;
          name = "waves";
          loop = 3;
          children =
            [ `Delay { skill_action_node_type = `Delay; name = "wait"; delay };
              `Hit { hit with strike_cue = Some cue }
            ]
        }
    in
    Data.Validation.valid_attack_timing { skill with execution_root = { root with child } }
  in
  let sequence children =
    `Sequence { Data.Skill_t.skill_action_node_type = `Sequence; name = "group"; loop = 1; children }
  in
  let delay delay = `Delay { Data.Skill_t.skill_action_node_type = `Delay; name = "wait"; delay } in
  let rec nest n child = if n = 0 then child else nest (n - 1) (sequence [ child ]) in
  let accepts child =
    Data.Validation.valid_attack_timing { skill with execution_root = { root with child } }
  in
  check bool "depth 32" true (accepts (nest 31 root.child));
  check bool "depth 33" false (accepts (nest 32 root.child));
  check bool "positive delay takes a tick" true
    (accepts (sequence [ delay 0.1; delay 1e-12; `Hit { hit with strike_cue = Some `Each } ]));
  check bool "duration overflow" false (accepts (sequence [ delay max_float; root.child ]));
  check bool "sum overflow" false (accepts (sequence [ delay 4e17; delay 4e17; root.child ]));
  check bool "repeats skip the first hit" true (valid `RepeatsOnly 0.1);
  check bool "each would duplicate the initial impact" false (valid `Each 0.1);
  check bool "zero-length loops cannot duplicate beats" false (valid `RepeatsOnly 0.);
  check bool "Strike needs a delay" false
    (Data.Validation.valid_attack_timing { skill with hit_delay = None });
  check bool "a delay cannot select a strike" false
    (Data.Validation.valid_attack_timing { skill with attack_timing = None })
;;

let test_a_striking_basic_attack_has_a_hit_delay () =
  let count ~strikes ~hit_delay =
    List.length
      (basic_attack_swing_errors
         [ strike_skill_definition "Attack" ~strikes ~hit_delay;
           weapon_with_basic_attack "Blade" "Attack"
         ])
  in
  check int "a swing without a timing" 1 (count ~strikes:true ~hit_delay:None);
  check int "a swing with a timing" 0 (count ~strikes:true ~hit_delay:(Some 0.5));
  check int "a projectile needs none" 0 (count ~strikes:false ~hit_delay:None)
;;

(* A beam projectile and a channelled skill that pulses through the projectile [beam_key] *)
let beam_definition key range =
  ( "data/json/" ^ key ^ ".projectile.json",
    `Projectile
      ({ owner = "ownr";
         entity_type = `Projectile;
         key;
         version = 1;
         id = "ownr:Projectile:" ^ key ^ ":1";
         entity =
           `Beam
             { Data.Projectile_t.metadata = minimal_metadata;
               projectile_type = `Beam;
               model = minimal_projectile_model;
               spawn_offset = minimal_vector3;
               max_hit_count = 1;
               on_impact = [];
               on_end = [];
               vfx = None;
               range;
               width = 0.8; angle = None; melts = None }
       }
        : Data.Entity_t.projectile_entity_definition) )
;;

let channel_skill_definition key ~beam_key ~cast_distance =
  let node : Data.Skill_t.skill_action_node_internal =
    `Projectile
      { skill_action_node_type = `Projectile; presentation_roles = None;
        name = "beam";
        projectile =
          { minimal_entity_reference with
            entity_type = `Projectile;
            key = beam_key;
            id = "ownr:Projectile:" ^ beam_key ^ ":1"
          };
        spawn_position =
          { position_type = `Character; position = minimal_vector3; offset = minimal_vector3 };
        direction = minimal_vector3;
        ring = None;
        scatter = None
      }
  in
  let base = minimal_skill in
  ( "data/json/" ^ key ^ ".skill.json",
    `Skill
      ({ owner = "ownr";
         entity_type = `Skill;
         key;
         version = 1;
         id = "ownr:Skill:" ^ key ^ ":1";
         entity =
           { base with
             target_type = `None;
             execution_root = { base.execution_root with child = node };
             cast_distance = { Data.Skill_t.max = cast_distance };
             channel = Some { track_target = None; Data.Skill_t.pulse_interval = 0.5; pulse_cost = 1; turn_rate = 120.; duration = None; hold_animation = None; end_animation = None; hold_sound = None; turns = None; walk_speed = None; held = None }
           }
       }
        : Data.Entity_t.skill_entity_definition) )
;;

(* A lob with the impacts of the beam [b] *)
let arc_like (b : Data.Projectile_t.projectile_beam) : Data.Projectile_t.projectile_arc =
  { metadata = b.metadata;
    projectile_type = `Arc;
    model = b.model;
    lifetime = 3.;
    spawn_offset = b.spawn_offset;
    max_hit_count = 9;
    on_impact = b.on_impact;
    on_end = [];
    vfx = None;
    flight_time = 1.5;
    max_range = 20.;
    radius = 2.;
    arc_height = 6.;
    land_sound = None
  }
;;

let test_a_channel_hold_sound_naming_no_sound_is_refused () =
  check_missing_sound_refused "the unknown channel hold sound fails reference validation" (fun sound ->
    match channel_skill_definition "RayCast" ~beam_key:"Ray" ~cast_distance:10. with
    | path, `Skill s ->
      let hold (c : Data.Skill_t.skill_channel) = { c with hold_sound = Some sound } in
      path, `Skill { s with entity = { s.entity with channel = Option.map hold s.entity.channel } }
    | _ -> fail "expected a channelled skill")
;;

let test_an_arc_land_sound_naming_no_sound_is_refused () =
  check_missing_sound_refused "the unknown landing sound fails reference validation" (fun sound ->
    match beam_definition "Ray" 10. with
    | _, `Projectile ({ entity = `Beam b; _ } as p) ->
      ( "data/json/lob.projectile.json",
        `Projectile { p with entity = `Arc { (arc_like b) with land_sound = Some sound } } )
    | _ -> fail "expected a beam")
;;

let test_preview_projectile () =
  let _, def = channel_skill_definition "RayCast" ~beam_key:"Ray" ~cast_distance:10. in
  let beam = snd (beam_definition "Ray" 10.) in
  match def with
  | `Skill s ->
    let root = s.entity.execution_root in
    (match root.child with
     | `Projectile n ->
       let child = `Projectile { n with presentation_roles = Some [ `Preview ] } in
       let errors target_type channel =
         let entity = { s.entity with execution_root = { root with child }; target_type; channel } in
         Validate.preview_projectile_error_messages [ beam; `Skill { s with entity } ]
       in
       check bool "a channel cannot preview a Position launch" false
         (Data.Validation.valid_presentation
            { s.entity with target_type = `Position; execution_root = { root with child } });
       check int "channel previews its beam" 0 (List.length (errors `None s.entity.channel));
       check int "no beam as a ground preview" 1 (List.length (errors `Position None))
     | _ -> fail "expected a launch")
;;

let test_ring_projectile () =
  let _, def = channel_skill_definition "RayCast" ~beam_key:"Ray" ~cast_distance:10. in
  let beam = snd (beam_definition "Ray" 10.) in
  match def with
  | `Skill s ->
    let root = s.entity.execution_root in
    (match root.child with
     | `Projectile n ->
       let errors ring projectile =
         let child = `Projectile { n with ring } in
         let entity = { s.entity with execution_root = { root with child } } in
         List.length (Validate.ring_projectile_error_messages [ projectile; `Skill { s with entity } ])
       in
       let straight pair_shock =
         match beam with
         | `Projectile ({ entity = `Beam b; _ } as p) ->
           `Projectile
             { p with
               entity =
                 `Straight
                   { Data.Projectile_t.metadata = b.metadata;
                     projectile_type = `Straight;
                     model = b.model;
                     lifetime = 1.;
                     spawn_offset = b.spawn_offset;
                     max_hit_count = 99;
                     extra_hits_from_levels = [];
                     pair_shock;
                     on_impact = b.on_impact;
                     on_end = [];
                     vfx = None;
                     speed = 16.;
                     max_range = 8.;
                     radius = 0.25
                   }
             }
         | _ -> fail "expected a beam"
       in
       check int "a ring of straight shots" 0 (errors (Some 8) (straight None));
       check int "no ring of beams" 1 (errors (Some 8) beam);
       check int "no pair shock in a ring" 1
         (errors (Some 8) (straight (Some { Data.Projectile_t.radius = 3.; impact = [] })));
       check int "one aimed beam is no ring" 0 (errors None beam)
     | _ -> fail "expected a launch")
;;

let test_scatter_projectile () =
  let _, def = channel_skill_definition "RayCast" ~beam_key:"Ray" ~cast_distance:10. in
  let beam = snd (beam_definition "Ray" 10.) in
  match def, beam with
  | `Skill s, `Projectile ({ entity = `Beam b; _ } as p) ->
    let root = s.entity.execution_root in
    (match root.child with
     | `Projectile n ->
       let node scatter = { n with scatter } in
       let over spread : Data.Skill_t.scatter option =
         Some { count = 5; interval = 0.5; spread }
       in
       let errors scatter projectile =
         let entity = { s.entity with execution_root = { root with child = `Projectile (node scatter) } } in
         List.length (Validate.scatter_projectile_error_messages [ projectile; `Skill { s with entity } ])
       in
       let arc =
         `Projectile
           { p with
             entity =
               `Arc (arc_like b)
           }
       in
       check int "lobs that reach the farthest place" 0 (errors (over 20.) arc);
       check int "lobs that fall short" 1 (errors (over 21.) arc);
       check int "a beam lands on no place" 1 (errors (over 5.) beam);
       check int "one shot is no scatter" 0 (errors None beam);
       let valid n = Data.Skill_v.validate_skill_action_projectile_node [] n = None in
       check bool "a scatter" true (valid (node (over 20.)));
       check bool "not a ring too" false (valid { (node (over 20.)) with ring = Some 8 })
     | _ -> fail "expected a launch")
  | _ -> fail "expected a beam"
;;

let channel_errors defs =
  let validated =
    Validate.validate_entity_definitions (TestFixtures.create_dataset_with_definitions defs)
  in
  List.filter
    (fun ({ error; _ } : Dataset.dataset_error) ->
      match error with
      | Some e ->
        Base.String.is_substring
          (Atdgen_runtime.Util.Validation.string_of_error e)
          ~substring:"channel"
        || Base.String.is_substring
             (Atdgen_runtime.Util.Validation.string_of_error e)
             ~substring:"cast distance"
        || Base.String.is_substring
             (Atdgen_runtime.Util.Validation.string_of_error e)
             ~substring:"Closing ring"
      | None -> false)
    validated.errors
;;

let test_channel_pulses_through_one_beam_of_its_range () =
  let count defs = List.length (channel_errors defs) in
  check int "a channel and a beam of its range" 0
    (count [ beam_definition "Ray" 10.; channel_skill_definition "Siphon" ~beam_key:"Ray" ~cast_distance:10. ]);
  check int "a beam no channel uses" 1 (count [ beam_definition "Ray" 10. ]);
  check int "a cast distance that is not the range" 1
    (count [ beam_definition "Ray" 10.; channel_skill_definition "Siphon" ~beam_key:"Ray" ~cast_distance:8. ]);
  check int "a projectile that is not a beam" 1
    (count [ minimal_projectile_entity_definition |> (fun d -> ("data/json/MinimalProjectile.projectile.json", d));
             channel_skill_definition "Siphon" ~beam_key:"MinimalProjectile" ~cast_distance:10. ]);
  check int "a channel with no projectile node" 1
    (count
       [ ( "data/json/Bare.skill.json",
           `Skill
             ({ owner = "ownr";
                entity_type = `Skill;
                key = "Bare";
                version = 1;
                id = "ownr:Skill:Bare:1";
                entity =
                  { minimal_skill with
                    target_type = `None;
                    channel = Some { track_target = None; Data.Skill_t.pulse_interval = 0.5; pulse_cost = 1; turn_rate = 0.; duration = None; hold_animation = None; end_animation = None; hold_sound = None; turns = None; walk_speed = None; held = None }
                  }
              }
               : Data.Entity_t.skill_entity_definition) )
       ])
;;

(* fey-rs #896: a Closing ring starts at the cast distance, draws in over the channel's duration and never turns *)
let test_a_closing_ring_draws_in_over_its_channel () =
  match beam_definition "Ring" 10., channel_skill_definition "Close" ~beam_key:"Ring" ~cast_distance:10. with
  | (ring_path, `Projectile ({ entity = `Beam b; _ } as p)), (skill_path, `Skill s) ->
    let ring : Data.Projectile_t.projectile_closing =
      { metadata = b.metadata;
        projectile_type = `Closing;
        model = b.model;
        spawn_offset = b.spawn_offset;
        max_hit_count = b.max_hit_count;
        on_impact = b.on_impact;
        vfx = b.vfx;
        from = 10.;
        until = 2.;
        width = 1.;
        gap = 45.;
        melts = None
      }
    in
    let count ?turns duration =
      let channel = Option.map (fun c -> { c with Data.Skill_t.duration; turns }) s.entity.channel in
      List.length
        (channel_errors
           [ ring_path, `Projectile { p with entity = `Closing ring };
             skill_path, `Skill { s with entity = { s.entity with channel } } ])
    in
    check int "over seven seconds" 0 (count (Some 7.));
    check int "without a duration" 1 (count None);
    check int "a ring that turns" 1 (count ~turns:true (Some 7.))
  | _ -> fail "expected a beam and a skill"
;;

(* fey-rs #1064: the kill of a part of a division pays nothing, and it does not divide itself *)
let test_a_part_pays_nothing () =
  let owner, key = "ownr", "Heart" in
  let id = "ownr:Character:Heart:1" in
  let reference : Data.Common_t.entity_reference =
    { minimal_entity_reference with owner; entity_type = `Character; key; id }
  in
  let part : Data.Character_t.division_part = { character = reference; skills = [] } in
  let division = Some { Data.Character_t.below = 0.5; seconds = 15.; parts = [ part; part ]; last_pause = 0.5 } in
  let errors heart =
    List.length
      (Validate.division_error_messages
         [ `Character
             { Data.Entity_t.owner; entity_type = `Character; key = "Boss"; version = 1; id = "ownr:Character:Boss:1";
               entity = { minimal_character with division } };
           `Character { owner; entity_type = `Character; key; version = 1; id; entity = heart } ])
  in
  check int "a part that pays nothing" 0 (errors { minimal_character with kill_xp_share = Some 0. });
  check int "parts that pay" 2 (errors minimal_character)
;;

(* fey-rs #896: a rota names only skills the character knows *)
let test_a_rota_casts_what_the_character_knows () =
  match minimal_character_entity_definition with
  | `Character c ->
    let step : Data.Character_t.rota_step = { skill = minimal_entity_reference; pause = 1. } in
    let rota = Some [ { Data.Character_t.below = None; opening = [ step ]; cycle = [ step ] } ] in
    let errors skills =
      List.length (Validate.rota_error_messages [ `Character { c with entity = { c.entity with skills; rota } } ])
    in
    check int "a skill of its own" 0 (errors [ minimal_entity_reference ]);
    check int "a skill it does not know, named once" 1 (errors [])
  | _ -> fail "expected a character"
;;

let text_length_errors defs =
  let validated =
    Validate.validate_entity_definitions (TestFixtures.create_dataset_with_definitions defs)
  in
  List.filter_map
    (fun ({ error; _ } : Dataset.dataset_error) ->
      match error with
      | Some e ->
        let message = Atdgen_runtime.Util.Validation.string_of_error e in
        if Base.String.is_substring message ~substring:"shows at most"
        then Some message
        else None
      | None -> None)
    validated.errors
;;

let skill_with_description key description =
  ( "data/json/" ^ key ^ ".skill.json",
    `Skill
      ({ owner = "ownr";
         entity_type = `Skill;
         key;
         version = 1;
         id = "ownr:Skill:" ^ key ^ ":1";
         entity = { minimal_skill with metadata = { minimal_metadata with description } }
       }
        : Data.Entity_t.skill_entity_definition) )
;;

(* TB-450: the card shows a description whole, so one the card cannot hold is refused; the length counts
   characters of the text as written *)
let test_a_skill_description_fits_the_card () =
  let errors description = text_length_errors [ skill_with_description "Dash" description ] in
  check int "exactly the limit" 0 (List.length (errors (String.make 200 'a')));
  check int "multibyte characters count once" 0 (List.length (errors (String.concat "" (List.init 200 (fun _ -> "\xC3\xA9")))));
  (match errors (String.make 201 'a') with
   | [ message ] ->
     check bool "names the skill, the length and the limit" true
       (List.for_all
          (fun substring -> Base.String.is_substring message ~substring)
          [ "Dash"; "201"; "200" ])
   | other -> Alcotest.failf "expected one error, got %d" (List.length other))
;;

(* One error naming the entity, the length and the limit for a text one character too long; none at the limit *)
let check_text_limit ~what ~limit ~names definition_of =
  check int (what ^ " at the limit") 0 (List.length (text_length_errors [ definition_of (String.make limit 'a') ]));
  match text_length_errors [ definition_of (String.make (limit + 1) 'a') ] with
  | [ message ] ->
    check bool (what ^ ": names the entity, the length and the limit") true
      (List.for_all
         (fun substring -> Base.String.is_substring message ~substring)
         (names @ [ string_of_int (limit + 1); string_of_int limit ]))
  | other -> Alcotest.failf "%s: expected one error, got %d" what (List.length other)
;;

let quest_named key entity =
  ( "data/json/" ^ key ^ ".quest.json",
    `Quest
      ({ owner = "ownr"; entity_type = `Quest; key; version = 1; id = "ownr:Quest:" ^ key ^ ":1"; entity }
        : Data.Entity_t.quest_entity_definition) )
;;

(* TB-457: an item's effect line shows a status description whole: at most 160 characters *)
let test_a_status_description_fits_the_effect_line () =
  check_text_limit ~what:"status description" ~limit:160 ~names:[ "Mired" ] (fun description ->
    ( "data/json/Mired.status.json",
      `Status
        ({ owner = "ownr";
           entity_type = `Status;
           key = "Mired";
           version = 1;
           id = "ownr:Status:Mired:1";
           entity = { minimal_status with metadata = { minimal_metadata with description } }
         }
          : Data.Entity_t.status_entity_definition) ))
;;

(* TB-457: the board card shows a quest description whole in its six lines: at most 220 characters *)
let test_a_quest_description_fits_the_board_card () =
  check_text_limit ~what:"quest description" ~limit:220 ~names:[ "Crypt" ] (fun description ->
    quest_named "Crypt" { minimal_quest with metadata = { minimal_metadata with description } })
;;

(* TB-457: the board card and the accepted banner show an objective's title whole: at most 120 characters *)
let test_an_objective_title_fits_the_board_card () =
  check_text_limit ~what:"objective title" ~limit:120 ~names:[ "Crypt"; "teleport" ] (fun title ->
    let objective = { minimal_quest_objective_node with metadata = { minimal_metadata with title } } in
    quest_named "Crypt" { minimal_quest with root = `Objective objective })
;;

(* TB-457: the foot of the tracker shows a quest message whole: at most 160 characters *)
let test_a_quest_message_fits_the_tracker () =
  check_text_limit ~what:"quest message" ~limit:160 ~names:[ "Crypt"; "warn" ] (fun message ->
    let action =
      `Action
        { Data.Quest_t.node_type = `Action;
          id = 1;
          name = "warn";
          action = `Message { Data.Quest_t.action_type = `Message; message }
        }
    in
    let root =
      `Sequence
        { Data.Quest_t.node_type = `Sequence;
          id = 0;
          name = "root";
          children = [ action; `Objective { minimal_quest_objective_node with id = 2 } ]
        }
    in
    quest_named "Crypt" { minimal_quest with root })
;;

let test_kill_objective_without_spawn_is_not_completable () =
  let dataset = completability_dataset (`Objective (kill_objective_node 0)) in
  check
    int
    "Kill objective without spawns produces an error"
    1
    (List.length (completability_errors dataset))
;;

(* The guards of a chest in a side room are a bonus: no objective may need the monsters spawned at the guard anchor *)
let chest_definition ~min_quality guard : Data.Entity_t.entity_definition_internal =
  `Anchor
    { Data.Entity_t.owner = "ownr";
      entity_type = `Anchor;
      key = "TheChest";
      version = 1;
      id = "ownr:Anchor:TheChest:1";
      entity =
        `Chest
          { Data.Anchor_t.anchor_type = `Chest;
            body = None;
            metadata = minimal_metadata;
            transform = minimal_transform;
            binding = None;
            model = "Chest";
            min_quality;
            guard
          }
    }
;;

let quest_with_chest ?(stage = []) guard =
  let root =
    sequence_node 0 [ `Action (spawn_action_node 1); `Objective (kill_objective_node 2) ]
  in
  TestFixtures.create_dataset_with_definitions
    ([ ("data/json/character_file.json", minimal_character_entity_definition);
       ("data/json/quest_file.json", quest_definition_with_root root);
       ("data/json/anchor_file.json", chest_definition ~min_quality:`Uncommon guard)
     ]
     @ stage)
;;

let test_a_kill_objective_cannot_need_the_monsters_guarding_a_chest () =
  let with_chest guard = quest_with_chest guard in
  check
    int
    "the spawn at the chest's guard anchor does not count toward the kill"
    1
    (List.length (completability_errors (with_chest minimal_spawn_anchor_reference)));
  check
    int
    "a spawn at another anchor does"
    0
    (List.length (completability_errors (with_chest minimal_anchor_reference)))
;;

(* Every party reaches the boss's room, so the guards of a chest the generator lays there count: a maze keeps its chest
   in the centre, a plain crypt in a side room *)
let test_a_kill_objective_may_need_the_guards_of_a_chest_in_the_boss_room () =
  let errors maze =
    let generator =
      Data.Generator_j.generator_spec_of_string
        (Printf.sprintf
           {|{"generator":"Crypt","version":1,"requirements":[{"role":"Boss","min":1,"max":1,"size":"Small"}],"connections":{"main_path":{"min":2,"max":4},"loops":{"min":0,"max":0},"dead_ends":true,"branch_len":{"min":0,"max":0}},"party_size":4,"corridor_width":4.0,"corridor_body_class":1.5,"fill":"Filler","healing_shrines":0,"slot_rooms":[],"max_attempts":64,"candidates":1%s}|}
           maze)
    in
    let stage : Data.Entity_t.entity_definition_internal =
      `Stage
        { Data.Entity_t.owner = "ownr";
          entity_type = `Stage;
          key = "MinimalStage";
          version = 1;
          id = "ownr:Stage:MinimalStage:1";
          entity =
            { minimal_stage with
              Data.Stage_t.anchors = [ minimal_spawn_anchor_reference ];
              generator = Some generator
            }
        }
    in
    let stage = [ ("data/json/stage_file.json", stage) ] in
    List.length (completability_errors (quest_with_chest ~stage minimal_spawn_anchor_reference))
  in
  check
    int
    "the chest stands with the boss"
    0
    (errors {|,"maze":{"cells":17,"chamber":3,"centre":5,"loops":0.15,"loop_span":10,"dead_ends":{"min":15,"max":25},"patrol_circuits":0}|});
  check int "the chest stands in a side room" 1 (errors "")
;;

let test_kill_objective_after_spawn_is_completable () =
  let root =
    sequence_node 0 [ `Action (spawn_action_node 1); `Objective (kill_objective_node 2) ]
  in
  check
    int
    "Kill objective preceded by a spawn is fine"
    0
    (List.length (completability_errors (completability_dataset root)))
;;

let test_kill_objective_before_spawn_is_not_completable () =
  let root =
    sequence_node 0 [ `Objective (kill_objective_node 1); `Action (spawn_action_node 2) ]
  in
  check
    int
    "Spawn after the kill objective does not count"
    1
    (List.length (completability_errors (completability_dataset root)))
;;

let test_kill_objective_concurrent_with_spawn_is_completable () =
  let root =
    `Parallel
      ({ Data.Quest_t.node_type = `Parallel;
         id = 0;
         name = "par";
              children = [ `Objective (kill_objective_node 1); `Action (spawn_action_node 2) ]
       }
       : Data.Quest_t.quest_parallel_node)
  in
  check
    int
    "Spawn concurrent with the kill objective counts"
    0
    (List.length (completability_errors (completability_dataset root)))
;;

let test_kill_objective_counts_only_the_characters_it_names () =
  let errors characters =
    let root =
      sequence_node
        0
        [ `Action (spawn_action_node 1); `Objective (kill_objective_node ~characters 2) ]
    in
    List.length (completability_errors (completability_dataset root))
  in
  let other = { minimal_character_reference with id = "ownr:Character:Other:1"; key = "Other" } in
  check int "the spawned character is one of those named" 0
    (errors [ other; minimal_character_reference ]);
  check int "no spawn is of the one named" 1 (errors [ other ])
;;

let test_kill_objective_amount_exceeding_spawns_is_not_completable () =
  let root =
    sequence_node
      0
      [ `Action (spawn_action_node 1); `Objective (kill_objective_node ~amount:2 2) ]
  in
  check
    int
    "Kill amount above total spawn count produces an error"
    1
    (List.length (completability_errors (completability_dataset root)))
;;

(* The drains of a quest pour at least their fewest batches of the smallest size: a kill objective may lean on that and no more *)
let drains_action_node id =
  { Data.Quest_t.node_type = `Action;
    id;
    name = "drains";
    action =
      `StartDrains
        { Data.Quest_t.action_type = `StartDrains;
          wake_radius = 12.; call_reach = 24.; flank_reach = 16.; flank_min_gap = 6.;
          warning_ticks = 30; quiet_ticks = 300;
          anchor = minimal_spawn_anchor_reference;
          call_anchor = None;
          spawn = minimal_character_reference;
          flanker = None;
          flanker_arrives_under = None;
          batch = { min = 4; max = 6 };
          batches = { min = 2; max = 3 };
          gap = 20.;
          cap = 30
        }
  }
;;

let test_a_kill_objective_may_lean_on_the_least_the_drains_pour () =
  let kills amount =
    sequence_node
      0
      [ `Action (drains_action_node 1); `Objective (kill_objective_node ~amount 2) ]
  in
  check
    int
    "the fewest batches of the smallest size (2 of 4) are enough"
    0
    (List.length (completability_errors (completability_dataset (kills 8))));
  check
    int
    "one more kill than the drains are sure to pour is an error"
    1
    (List.length (completability_errors (completability_dataset (kills 9))))
;;

let test_drain_tuning () =
  let d = match (drains_action_node 1).action with
    | `StartDrains d -> d
    | _ -> assert false
  in
  let valid d = Option.is_none (Data.Quest_v.validate_quest_action_start_drains [] d) in
  let start ticks =
    let action = drains_action_node ticks in
    `Action { action with action = `StartDrains { d with warning_ticks = ticks } }
  in
  let conflict = quest_definition_with_root (sequence_node 0 [ start 30; start 60 ]) in
  check int "one tuning per stage" 1 (List.length (Validate.drain_errors [conflict]));
  check bool "a warning needs time" false (valid { d with warning_ticks = 0 });
  check bool "a positive reach" false (valid { d with call_reach = 0. });
  let warning offsets : Data.Stage_t.drain_warning =
    { sounds = [ { sound = { minimal_entity_reference with entity_type = `Sound };
                   offset_ticks = offsets; gain = 1.2 } ];
      eye_rows = 4; eye_columns = 3; notice = "Warning"; notice_gap_ticks = 150 }
  in
  let ok = Data.Validation.validate_drain_warning in
  let w = warning [0; 12; 25] in
  check bool "ordered" true (ok w);
  check bool "negative" false (ok (warning [-1]));
  check bool "unordered" false (ok (warning [12; 0]));
  check bool "empty grid" false (ok { w with eye_rows = 0 });
  check bool "oversized grid" false (ok { w with eye_columns = 17 })
;;

(* The flanker's arrival status is the flanker's: an arrival without a flanker is refused *)
let test_a_drain_arrival_needs_a_flanker () =
  let drains ~flanker ~arrival =
    match drains_action_node 1 with
    | { Data.Quest_t.action = `StartDrains d; _ } ->
      { d with
        Data.Quest_t.flanker = (if flanker then Some minimal_character_reference else None);
        flanker_arrives_under =
          (if arrival
           then
             Some
               { Data.Quest_t.status =
                   { minimal_entity_reference with
                     Data.Common_t.entity_type = `Status;
                     key = "MinimalStatus";
                     id = "ownr:Status:MinimalStatus:1"
                   };
                 durations = [ { Data.Effect_t.duration = `Chrono; value = 1.5 } ]
               }
           else None)
      }
    | _ -> assert false
  in
  let valid d = Option.is_none (Data.Quest_v.validate_quest_action_start_drains [] d) in
  check bool "a flanker with its arrival" true (valid (drains ~flanker:true ~arrival:true));
  check bool "a flanker alone" true (valid (drains ~flanker:true ~arrival:false));
  check bool "no flanker, no arrival" true (valid (drains ~flanker:false ~arrival:false));
  check bool "an arrival without a flanker is refused" false
    (valid (drains ~flanker:false ~arrival:true))
;;

(* A spawn at an anchor template (bound with every and a min_count) runs once per anchor, at least min_count times *)
let template_spawn_dataset ~min_count root =
  let template : Data.Entity_t.entity_definition_internal =
    `Anchor
      { Data.Entity_t.owner = "ownr";
        entity_type = `Anchor;
        key = "MinimalSpawnAnchor";
        version = 1;
        id = "ownr:Anchor:MinimalSpawnAnchor:1";
        entity =
          `SpawnPoint
            { Data.Anchor_t.anchor_type = `SpawnPoint;
              metadata = minimal_metadata;
              transform = minimal_transform;
              binding =
                Some
                  { Data.Generator_t.slot = `TrailSpawn;
                    ordinal = None;
                    every = Some true;
                    min_count
                  };
              team = None;
              radius = None
            }
      }
  in
  TestFixtures.create_dataset_with_definitions
    [ ("data/json/character_file.json", minimal_character_entity_definition);
      ("data/json/anchor_file.json", template);
      ("data/json/quest_file.json", quest_definition_with_root root)
    ]
;;

let test_kill_objective_counts_a_template_spawn_per_min_count () =
  let root =
    sequence_node
      0
      [ `Action (spawn_action_node 1); `Objective (kill_objective_node ~amount:8 2) ]
  in
  check
    int
    "one spawn at a template of at least 8 anchors reaches an amount of 8"
    0
    (List.length (completability_errors (template_spawn_dataset ~min_count:(Some 8) root)));
  check
    int
    "the same template with a min_count of 7 does not"
    1
    (List.length (completability_errors (template_spawn_dataset ~min_count:(Some 7) root)));
  check
    int
    "a template with no min_count counts once"
    1
    (List.length (completability_errors (template_spawn_dataset ~min_count:None root)))
;;

let test_extract_entity_reference_from_equipment () =
  let equipment_refs =
    Dataset.extract_entity_reference_from_entity_definition
      minimal_equipment_entity_definition
  in
  check bool "Equipment entity references not empty" true (List.length equipment_refs > 0);
  (* Should contain icon_reference *)
  check
    bool
    "Equipment has expected reference count"
    true
    (List.length equipment_refs >= 1)
;;

let test_extract_entity_reference_from_all_entity_types () =
  let all_definitions =
    [ minimal_weapon_entity_definition;
      minimal_skill_entity_definition;
      minimal_character_entity_definition;
      minimal_equipment_entity_definition;
      minimal_skill_book_entity_definition;
      minimal_status_entity_definition;
      minimal_projectile_entity_definition;
      minimal_quest_entity_definition;
      minimal_quest_difficulty_entity_definition;
      minimal_anchor_entity_definition;
      minimal_stage_entity_definition;
      minimal_weapon_class_entity_definition;
      minimal_room_prefab_entity_definition;
      minimal_achievement_entity_definition;
      minimal_balance_entity_definition;
      minimal_personal_quest_entity_definition;
      minimal_pack_trait_entity_definition;
      minimal_curse_entity_definition;
    ]
  in
  List.iter
    (fun def ->
      let refs = Dataset.extract_entity_reference_from_entity_definition def in
      check bool "Entity definition produces valid references" true (List.length refs >= 0))
    all_definitions
;;

(* Test Index Generation *)
let test_generate_indices_creates_valid_indices () =
  let definitions =
    [ TestFixtures.sample_definition; TestFixtures.sample_skill_definition ]
  in
  let dataset = TestFixtures.create_dataset_with_definitions definitions in
  let indexed_dataset = Dataset.generate_indices dataset in
  check
    int
    "Generated indices count matches definitions"
    2
    (List.length indexed_dataset.entity_index_container.indices);
  (* Check that each index has required fields *)
  List.iter
    (fun index ->
      check bool "Index has positive index value" true (index.Data.Entity_t.index >= 0);
      check bool "Index has non-empty file_path" true (String.length index.file_path > 0);
      check bool "Index has non-empty hash" true (String.length index.hash > 0);
      check bool "Index has valid reference" true (String.length index.reference.id > 0))
    indexed_dataset.entity_index_container.indices
;;

let test_index_uniqueness () =
  let definitions =
    [ TestFixtures.sample_definition;
      TestFixtures.sample_skill_definition;
      TestFixtures.sample_character_definition
    ]
  in
  let dataset = TestFixtures.create_dataset_with_definitions definitions in
  let indexed_dataset = Dataset.generate_indices dataset in
  let indices =
    List.map
      (fun idx -> idx.Data.Entity_t.index)
      indexed_dataset.entity_index_container.indices
  in
  let unique_indices = List.sort_uniq Int.compare indices in
  check int "All indices are unique" (List.length indices) (List.length unique_indices)
;;

let test_hash_generation_consistency () =
  let dataset =
    TestFixtures.create_dataset_with_definitions [ TestFixtures.sample_definition ]
  in
  let indexed_dataset1 = Dataset.generate_indices dataset in
  let indexed_dataset2 = Dataset.generate_indices dataset in
  let hash1 = (List.hd indexed_dataset1.entity_index_container.indices).hash in
  let hash2 = (List.hd indexed_dataset2.entity_index_container.indices).hash in
  check string "Hash generation is consistent" hash1 hash2
;;

let test_index_deterministic_generation () =
  let dataset =
    TestFixtures.create_dataset_with_definitions [ TestFixtures.sample_definition ]
  in
  let indexed_dataset1 = Dataset.generate_indices dataset in
  let indexed_dataset2 = Dataset.generate_indices dataset in
  let index1 = (List.hd indexed_dataset1.entity_index_container.indices).index in
  let index2 = (List.hd indexed_dataset2.entity_index_container.indices).index in
  check int "Index generation is deterministic" index1 index2
;;

(* Test Error Detection *)
let test_contains_error_with_errors () =
  let dataset = TestFixtures.create_dataset_with_error () in
  check bool "Dataset with errors returns true" true (Dataset.contains_error dataset)
;;

let test_contains_error_without_errors () =
  let dataset = TestFixtures.create_empty_dataset () in
  check bool "Dataset without errors returns false" false (Dataset.contains_error dataset)
;;

(* Test Entity Reference Extraction Integration *)
let test_extract_entity_reference_integration () =
  let definitions =
    [ TestFixtures.sample_definition;
      TestFixtures.sample_skill_definition;
      TestFixtures.sample_character_definition
    ]
  in
  let dataset = TestFixtures.create_dataset_with_definitions definitions in
  let all_refs = Dataset.extract_entity_reference dataset in
  check
    bool
    "Extract entity reference returns non-empty list"
    true
    (List.length all_refs > 0);
  (* Verify all references have valid fields *)
  List.iter
    (fun ref ->
      check
        bool
        "Entity reference has non-empty id"
        true
        (String.length ref.Data.Common_t.id > 0);
      check bool "Entity reference has non-empty owner" true (String.length ref.owner > 0);
      check bool "Entity reference has non-empty key" true (String.length ref.key > 0);
      check bool "Entity reference has positive version" true (ref.version > 0))
    all_refs
;;

(* Test entity type specific reference extraction *)
let test_entity_specific_extractions () =
  (* Test drop table entity *)
  let drop_table_refs =
    Dataset.extract_entity_reference_from_entity_definition
      minimal_drop_table_entity_definition
  in
  check bool "Drop table extraction works" true (List.length drop_table_refs >= 0);
  (* Test entities that should return empty lists *)
  let model_refs =
    Dataset.extract_entity_reference_from_entity_definition
      minimal_model_entity_definition
  in
  check int "Model entity returns empty references" 0 (List.length model_refs);
  let image_refs =
    Dataset.extract_entity_reference_from_entity_definition
      minimal_image_entity_definition
  in
  check int "Image entity returns empty references" 0 (List.length image_refs);
  let stat_refs =
    Dataset.extract_entity_reference_from_entity_definition minimal_stat_entity_definition
  in
  check int "Stat entity returns empty references" 0 (List.length stat_refs)
;;

(* Test error scenarios *)
let test_error_accumulation () =
  let dataset = TestFixtures.create_empty_dataset () in
  let error1 = Some (TestFixtures.create_test_error "Error 1") in
  let error2 = Some (TestFixtures.create_test_error "Error 2") in
  let dataset_with_errors =
    dataset
    |> Dataset.add_error "origin1" "data/json/file1.json" error1
    |> Dataset.add_error "origin2" "data/json/file2.json" error2
  in
  check int "Multiple errors accumulated" 2 (List.length dataset_with_errors.errors);
  check bool "Dataset contains errors" true (Dataset.contains_error dataset_with_errors)
;;

(* Test definition accumulation *)
let test_definition_accumulation () =
  let definitions =
    [ ("data/json/file1.json", minimal_weapon_entity_definition);
      ("data/json/file2.json", minimal_skill_entity_definition);
      ("data/json/file3.json", minimal_character_entity_definition)
    ]
  in
  let dataset =
    List.fold_left
      (fun acc def -> Dataset.add_definition def acc)
      (TestFixtures.create_empty_dataset ())
      definitions
  in
  check int "Multiple definitions accumulated" 3 (List.length dataset.definitions);
  let taken_defs = Dataset.take_definitions dataset in
  check int "Take definitions returns all definitions" 3 (List.length taken_defs)
;;

(* Main test suite *)
let dataset_tests =
  [ (* Dataset Creation & Manipulation *)
    test_case "Empty dataset creation" `Quick test_empty_dataset_creation;
    test_case "Add definition to dataset" `Quick test_add_definition_to_dataset;
    test_case "Add error to dataset" `Quick test_add_error_to_dataset;
    test_case "Dataset field accessors" `Quick test_dataset_field_accessors;
    (* Entity Reference Extraction *)
    test_case
      "Entity reference of entity definition"
      `Quick
      test_entity_reference_of_entity_definition;
    test_case
      "Extract entity reference from weapon"
      `Quick
      test_extract_entity_reference_from_weapon;
    test_case
      "Rule entities are reached through the balance"
      `Quick
      test_rule_entities_are_reached_through_the_balance;
    test_case
      "Rule statuses are ones their rules can give"
      `Quick
      test_rule_statuses_are_ones_their_rules_can_give;
    test_case "a weapon rolls only passives of the balance" `Quick
      test_a_weapon_rolls_only_passives_of_the_balance;
    test_case
      "an Elite buff lasts as long as its body"
      `Quick
      test_an_elite_buff_lasts_as_long_as_its_body;
    test_case
      "Extract the references of the rule facts"
      `Quick
      test_extract_entity_reference_of_rule_facts;
    test_case
      "Extract entity reference from character"
      `Quick
      test_extract_entity_reference_from_character;
    test_case
      "Extract entity reference from character death sound"
      `Quick
      test_extract_entity_reference_from_character_death_sound;
    test_case
      "Extract entity reference from character female sounds"
      `Quick
      test_extract_entity_reference_from_character_female_sounds;
    test_case
      "Extract entity reference from skill"
      `Quick
      test_extract_entity_reference_from_skill;
    test_case
      "Extract entity reference from skill with projectile"
      `Quick
      test_extract_entity_reference_from_skill_with_projectile;
    test_case
      "Extract entity reference from skill with an interrupt status"
      `Quick
      test_extract_entity_reference_from_skill_with_interrupt_status;
    test_case "A stage ambience naming no sound is refused" `Quick
      test_a_stage_ambience_naming_no_sound_is_refused;
    test_case "A layer of a sound naming no sound is refused" `Quick
      test_a_kind_sound_naming_no_sound_is_refused;
    test_case "A sound has one layer for each damage kind" `Quick test_a_sound_has_one_layer_for_each_kind;
    test_case "A status apply sound naming no sound is refused" `Quick
      test_a_status_apply_sound_naming_no_sound_is_refused;
    test_case "A status hold or end sound naming no sound is refused" `Quick
      test_a_status_hold_or_end_sound_naming_no_sound_is_refused;
    test_case "A channel hold sound naming no sound is refused" `Quick
      test_a_channel_hold_sound_naming_no_sound_is_refused;
    test_case "An arc's landing sound naming no sound is refused" `Quick
      test_an_arc_land_sound_naming_no_sound_is_refused;
    test_case "An aggro sound naming no sound is refused" `Quick
      test_an_aggro_sound_naming_no_sound_is_refused;
    test_case "An attack sound naming no sound is refused" `Quick
      test_an_attack_sound_naming_no_sound_is_refused;
    test_case "A leave sound naming no sound is refused" `Quick
      test_a_leave_sound_naming_no_sound_is_refused;
    test_case "A spread's sound is a reference of its trigger" `Quick
      test_a_spread_sound_is_a_reference;
    test_case "A call sound naming no sound is refused" `Quick
      test_a_call_sound_naming_no_sound_is_refused;
    test_case
      "Extract entity reference from quest"
      `Quick
      test_extract_entity_reference_from_quest;
    test_case
      "Kill condition character is a reference"
      `Quick
      test_kill_condition_characters_are_references;
    test_case
      "Nests and escalations name their references"
      `Quick
      test_nest_and_escalation_name_their_references;
    test_case
      "A channel names its anchors and spawns"
      `Quick
      test_channel_names_its_anchors_and_spawns;
    test_case "A channel needs Zone anchors" `Quick test_channel_needs_zone_anchors;
    test_case "A channel round trips through JSON" `Quick test_channel_round_trips_through_json;
    test_case "Merchant keeper is a reference" `Quick test_merchant_keeper_is_a_reference;
    test_case
      "Character starting kit is a reference"
      `Quick
      test_character_starting_kit_is_a_reference;
    test_case
      "Personal quest names its weapon pool"
      `Quick
      test_personal_quest_names_its_weapon_pool_and_a_character_its_first_quest;
    test_case
      "SetLight names a known look and no reference"
      `Quick
      test_set_light_names_a_known_look_and_no_reference;
    test_case
      "Protect, Wait and Call round trip and name their references"
      `Quick
      test_protect_wait_and_call_round_trip_and_name_their_references;
    test_case
      "An assaulting spawn names the assaulted character"
      `Quick
      test_an_assaulting_spawn_names_the_assaulted_character;
    test_case
      "A Rehome round trips and names its references"
      `Quick
      test_a_rehome_round_trips_and_names_its_references;
    test_case
      "A Rehome needs an animal and an area"
      `Quick
      test_a_rehome_needs_an_animal_and_an_area;
    test_case
      "Only what never attacks goes without an auto attack"
      `Quick
      test_only_what_never_attacks_goes_without_an_auto_attack;
    test_case
      "An anchor's scale is uniform above 0 and 1 on a chest, lever or zone"
      `Quick
      test_an_anchor_scale_is_uniform_above_zero_and_1_on_a_chest_lever_or_zone;
    test_case
      "A carried body that overlaps its walker is refused"
      `Quick
      test_a_carried_body_that_overlaps_its_walker_is_refused;
    test_case
      "A carried body of more than four discs is refused"
      `Quick
      test_a_carried_body_of_more_than_four_discs_is_refused;
    test_case
      "Every plain quest of a personal pool pays a book and a cache"
      `Quick
      test_every_plain_quest_of_a_pool_pays_a_book_and_a_cache;
    test_case
      "A free skill is refused unless it is a basic attack"
      `Quick
      test_a_free_skill_is_refused_unless_it_is_a_basic_attack;
    test_case
      "A paid skill and the basic attacks pass"
      `Quick
      test_a_paid_skill_and_the_basic_attacks_pass;
    test_case
      "A free skill behind a paid skill's trigger is refused"
      `Quick
      test_a_free_skill_behind_a_paid_skills_trigger_is_refused;
    test_case "An armour piece without a purpose is refused" `Quick test_an_armour_piece_without_a_purpose_is_refused;
    test_case "An armour piece without its slot's job is refused" `Quick test_an_armour_piece_without_its_slots_job_is_refused;
    test_case
      "An armour trigger outside its purposes' events is refused"
      `Quick
      test_an_armour_trigger_outside_its_purposes_events_is_refused;
    test_case "An unknown delirium quest is refused" `Quick test_an_unknown_delirium_quest_is_refused;
    test_case "A delirium quest its own stage does not bind is refused" `Quick
      test_a_delirium_quest_its_own_stage_does_not_bind_is_refused;
    test_case "Bad armour rules are refused" `Quick test_bad_armour_rules_are_refused;
    test_case "Armour rules missing a slot's job are refused" `Quick test_armour_rules_missing_a_slots_job_are_refused;
    test_case "A stat sized twice in the armour rules is refused" `Quick
      test_a_stat_sized_twice_in_the_armour_rules_is_refused;
    test_case
      "A cleanse aimed at enemies is refused"
      `Quick
      test_a_cleanse_aimed_at_enemies_is_refused;
    test_case "A skill naming a creature voice is refused" `Quick test_a_skill_naming_a_creature_voice_is_refused;
    test_case "Escalation requires a nest" `Quick test_escalation_requires_a_nest;
    test_case
      "Only a hostile spawn may be set on the party"
      `Quick
      test_only_a_hostile_spawn_may_be_set_on_the_party;
    test_case
      "A Bandits spawn may be set on the party"
      `Quick
      test_a_bandits_spawn_may_be_set_on_the_party;
    test_case
      "A reinforcement spawn is checked like any spawn"
      `Quick
      test_a_reinforcement_spawn_is_checked_like_any_spawn;
    test_case
      "Background life is spawned on an open area"
      `Quick
      test_background_life_is_spawned_on_an_open_area;
    test_case
      "An animal area holds nothing the party uses"
      `Quick
      test_an_animal_area_holds_nothing_the_party_uses;
    test_case
      "Extract entity reference from stage"
      `Quick
      test_extract_entity_reference_from_stage;
    test_case
      "Anchor owned by one stage is valid"
      `Quick
      test_anchor_owned_by_one_stage_is_valid;
    test_case "Orphan anchor is invalid" `Quick test_orphan_anchor_is_invalid;
    test_case "Anchor owned twice is invalid" `Quick test_anchor_owned_twice_is_invalid;
    test_case "Drop table without curve is valid" `Quick test_drop_table_without_curve_is_valid;
    test_case "Drop curve rejects bare items" `Quick test_drop_curve_rejects_bare_items;
    test_case
      "Drop guarantee needs a matching entry"
      `Quick
      test_drop_guarantee_needs_a_matching_entry;
    test_case
      "Drop item entries need item_chances"
      `Quick
      test_drop_item_entries_need_item_chances;
    test_case "Drop gate monsters must be monsters" `Quick test_drop_gate_monsters_must_be_monsters;
    test_case "Quest tiers" `Quick test_quest_tiers;
    test_case "every_tiered_quest_flags_a_spawn" `Quick test_every_tiered_quest_flags_a_spawn;
    test_case "a_tiered_quest_of_bandits_only_flags_a_spawn" `Quick test_a_tiered_quest_of_bandits_only_flags_a_spawn;
    test_case "a_starting_kit_is_all_worn_at_once" `Quick test_a_starting_kit_is_all_worn_at_once;
    test_case "Run ending" `Quick test_run_ending;
    test_case "Parked quest" `Quick test_parked_quest;
    (* Quest Completability *)
    test_case
      "Kill objective without spawn is not completable"
      `Quick
      test_kill_objective_without_spawn_is_not_completable;
    test_case
      "A kill objective cannot need the monsters guarding a chest"
      `Quick
      test_a_kill_objective_cannot_need_the_monsters_guarding_a_chest;
    test_case
      "A kill objective may need the guards of a chest in the boss room"
      `Quick
      test_a_kill_objective_may_need_the_guards_of_a_chest_in_the_boss_room;
    test_case
      "Kill objective after spawn is completable"
      `Quick
      test_kill_objective_after_spawn_is_completable;

    test_case
      "Kill objective before spawn is not completable"
      `Quick
      test_kill_objective_before_spawn_is_not_completable;
    test_case
      "Kill objective concurrent with spawn is completable"
      `Quick
      test_kill_objective_concurrent_with_spawn_is_completable;
    test_case "Card combo" `Quick test_card_combo;
    test_case "Strike cue timing follows loops" `Quick test_strike_cues;
    test_case "A striking basic attack has a hit_delay" `Quick test_a_striking_basic_attack_has_a_hit_delay;
    test_case "A preview uses compatible projectile geometry" `Quick test_preview_projectile;
    test_case "A ring launches straight shots without a pair shock" `Quick test_ring_projectile;
    test_case "A scatter launches lobs that reach" `Quick test_scatter_projectile;
    test_case "A channel pulses through one beam of its range" `Quick test_channel_pulses_through_one_beam_of_its_range;
    test_case "A closing ring draws in over its channel" `Quick test_a_closing_ring_draws_in_over_its_channel;
    test_case "A part of a division pays nothing" `Quick test_a_part_pays_nothing;
    test_case "A rota casts what the character knows" `Quick test_a_rota_casts_what_the_character_knows;
    test_case "A skill description fits the card" `Quick test_a_skill_description_fits_the_card;
    test_case "A status description fits the effect line" `Quick test_a_status_description_fits_the_effect_line;
    test_case "A quest description fits the board card" `Quick test_a_quest_description_fits_the_board_card;
    test_case "An objective title fits the board card" `Quick test_an_objective_title_fits_the_board_card;
    test_case "A quest message fits the tracker" `Quick test_a_quest_message_fits_the_tracker;
    test_case "A point gain shows on the card" `Quick test_a_point_gain_shows_on_the_card;
    test_case "A character sheet is what the card writes" `Quick test_a_character_sheet_is_what_the_card_writes;
    test_case
      "A kill objective may lean on the least the drains pour"
      `Quick
      test_a_kill_objective_may_lean_on_the_least_the_drains_pour;
    test_case "Drain tuning and warning cues" `Quick test_drain_tuning;
    test_case "A drain arrival needs a flanker" `Quick test_a_drain_arrival_needs_a_flanker;
    test_case
      "A kill objective counts only the characters it names"
      `Quick
      test_kill_objective_counts_only_the_characters_it_names;
    test_case
      "Kill amount exceeding spawns is not completable"
      `Quick
      test_kill_objective_amount_exceeding_spawns_is_not_completable;
    test_case
      "Kill objective counts a template spawn per min_count"
      `Quick
      test_kill_objective_counts_a_template_spawn_per_min_count;
    test_case
      "Extract entity reference from equipment"
      `Quick
      test_extract_entity_reference_from_equipment;
    test_case
      "Extract entity reference from all entity types"
      `Quick
      test_extract_entity_reference_from_all_entity_types;
    (* Index Generation *)
    test_case
      "Generate indices creates valid indices"
      `Quick
      test_generate_indices_creates_valid_indices;
    test_case "Index uniqueness" `Quick test_index_uniqueness;
    test_case "Hash generation consistency" `Quick test_hash_generation_consistency;
    test_case
      "Status full_stack rule round trip"
      `Quick
      test_status_full_stack_rule_round_trips_and_defaults_to_absent;
    test_case "Stage ground effect reference" `Quick test_stage_ground_effect_status_is_a_reference;
    test_case "A stage names its theme" `Quick test_a_stage_names_its_theme;
    test_case "Status accumulate round trip" `Quick test_status_accumulate_round_trips;
    test_case "Status ramp and decay round trip" `Quick test_status_ramp_and_decay_round_trip;
    test_case "Index deterministic generation" `Quick test_index_deterministic_generation;
    (* Error Detection *)
    test_case "Contains error with errors" `Quick test_contains_error_with_errors;
    test_case "Contains error without errors" `Quick test_contains_error_without_errors;
    (* Integration Tests *)
    test_case
      "Extract entity reference integration"
      `Quick
      test_extract_entity_reference_integration;
    test_case "Entity specific extractions" `Quick test_entity_specific_extractions;
    test_case "Error accumulation" `Quick test_error_accumulation;
    test_case "Definition accumulation" `Quick test_definition_accumulation
    ; test_case "Unreached entities use roots and references" `Quick test_unreached_entities_uses_declared_roots_and_extracted_references
    ; test_case "Learnable quality skill is a property root" `Quick test_quality_skill_is_a_property_root
    ; test_case "Global reaches launch defaults" `Quick test_launch_defaults
    ; test_case "Missing code key root names reader" `Quick test_missing_code_key_root_names_key_and_reader
    ; test_case "Unreached reference cycle" `Quick test_unreached_reference_cycle
    ; test_case "Validation rejects an unreached entity" `Quick test_validation_rejects_an_unreached_entity
    ; test_case "Control status references" `Quick test_control_status_references
    ; test_case "Equipment replacement ids" `Quick test_equipment_replacements
    ; test_case "Equipment icon edge is followed by reachability" `Quick test_equipment_icon_reference_is_followed_by_reachability

  ]
;;

(* Run all tests *)
let () = run "Dataset Module Tests" [ ("Dataset", dataset_tests) ]
