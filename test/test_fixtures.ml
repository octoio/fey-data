(* Test fixtures for shared test data *)

(* Sample entity definitions for testing *)
let sample_weapon_json =
  {|
{
  "id": "test_sword_001",
  "owner": "player",
  "type": "Weapon",
  "key": "sword_basic",
  "version": 1,
  "entity": {
    "metadata": {
      "name": "Basic Sword",
      "description": "A simple iron sword"
    },
    "icon_reference": "sword_icon",
    "model_reference": "sword_model",
    "weapon_category": "Sword",
    "damage": 25.0,
    "attack_speed": 1.0,
    "range": 1.5,
    "requirements": [],
    "stat_modifiers": {
      "vit": 0, "str": 5, "_int": 0, "dex": 0,
      "armor": 0, "magic_resist": 0, "health": 0, "mana": 0,
      "damage_taken_modifier": 0.0, "damage_modifier": 0.0,
      "movement_speed": 0.0, "movement_speed_modifier": 0.0,
      "attack_speed": 0.0, "attack_power": 10.0, "ability_power": 0.0,
      "critical_chance": 0.0, "critical_damage": 0.0,
      "cooldown_reduction": 0.0, "dodge_chance": 0.0,
      "mana_regen": 0.0, "health_regen": 0.0,
      "experience_modifier": 0.0, "gold_modifier": 0.0,
      "life_steal": 0.0, "health_modifier": 1.0
    },
    "equip_index": "MainHand",
    "sheathe_location": "Back",
    "basic_attack": null
  }
}
|}
;;

let sample_character_json =
  {|
{
  "id": "test_char_001",
  "owner": "system",
  "type": "Character",
  "key": "warrior_basic",
  "version": 1,
  "entity": {
    "metadata": {
      "name": "Basic Warrior",
      "description": "A starting warrior character"
    },
    "icon_reference": "warrior_icon",
    "model_reference": "warrior_model",
    "character_class": "Warrior",
    "level": 1,
    "experience": 0,
    "stats": {
      "vit": 10, "str": 15, "_int": 5, "dex": 8,
      "armor": 5, "magic_resist": 2, "health": 100, "mana": 20
    }
  }
}
|}
;;

let sample_invalid_json =
  {|
{
  "id": "invalid_item",
  "owner": "",
  "type": "Unknown",
  "key": "",
  "version": -1,
  "entity": null
}
|}
;;

(* Test file paths *)
let test_data_dir = "test/data"
let sample_weapon_file = test_data_dir ^ "/sample_weapon.json"
let sample_character_file = test_data_dir ^ "/sample_character.json"
let sample_invalid_file = test_data_dir ^ "/sample_invalid.json"

(* Helper functions for creating test datasets *)
let create_empty_dataset () =
  Gamedata.Dataset.
    { entity_index_container = { indices = [] }; definitions = []; errors = [] }
;;

let create_test_error message field =
  Atdgen_runtime.Util.Validation.error ~msg:message [ `Field field ]
;;

let create_sample_dataset_with_error () =
  let dataset = create_empty_dataset () in
  let error = Some (create_test_error "Test validation error" "test_field") in
  Gamedata.Dataset.add_error "__LOC__" "test/sample.json" error dataset
;;

(* Test constants *)
let test_constants =
  object
    method max_test_entities = 100
    method default_timeout_ms = 5000
    method test_batch_size = 10
    method sample_entity_count = 3
  end
;;

(* Minimal valid metadata *)
let minimal_metadata = { Data.Common_t.title = "t"; description = "d" }

(* Minimal valid entity_reference *)
let minimal_entity_reference =
  { Data.Common_t.owner = "ownr";
    entity_type = `Image;
    key = "img";
    version = 1;
    id = "ownr:Image:img:1"
  }
;;

let minimal_int_range : Data.Common_t.int_range = { min = 0; max = 0 }
let minimal_float_range : Data.Common_t.float_range = { min = 0.0; max = 0.0 }

(* Minimal valid model_anchor_set *)
let minimal_model_anchor_set =
  { Data.Model_t.model_reference = minimal_entity_reference; anchors = [] }
;;

(* Minimal valid weapon *)
let minimal_weapon =
  { Data.Weapon_t.metadata = minimal_metadata;
    category = `OneHandSword;
    hand = `MainHand;
    off_hands = [ `Shield ];
    quality = `Common;
    sheathe_location = `Hips;
    icon_reference = minimal_entity_reference;
    critical_against = None;
    purse = None;
    base_stat_affixes = [];
    random_stat_affix_count = minimal_int_range;
    random_stat_affixes = [];
    basic_attack = None;
    model_anchor_set = minimal_model_anchor_set;
    min_level = None;
    visual = None;
    triggers = None;
    passives = None
  }
;;

(* Minimal valid skill *)
let minimal_skill =
  let open Data.Skill_v in
  let open Data.Requirement_v in
  let minimal_requirement_eval =
    create_requirement_evaluation ~operator:`All ~requirements:[] ()
  in
  let minimal_child_node =
    `Delay
      (create_skill_action_delay_node
         ~skill_action_node_type:`Delay
         ~name:"minimal"
         ~delay:0.0
         ())
  in
  let minimal_execution_root =
    create_skill_action_requirement_node
      ~skill_action_node_type:`Requirement
      ~name:"root"
      ~requirements:minimal_requirement_eval
      ~child:minimal_child_node
      ()
  in
  { Data.Skill_t.metadata = minimal_metadata;
    icon_glyph = None;
    icon_element = None;
    heal_role = None;
    revive_as_heal = None;
    fizzle_on_move_failure = None;
    charge = None;
    quality = `Common;
    icon_reference = minimal_entity_reference;
    categories = [ `Offense ];
    cost = { Data.Skill_t.mana = 0 };
    cooldown = 0.0;
    target_type = `Enemy;
    kind = `Physical;
    execution_root = minimal_execution_root;
    cast_distance = { Data.Skill_t.max = 0.0 };
    experience = None;
    walk_while_casting = None;
    cancels_cast = None;
    channel = None;
    interruptible = None;
    breaks_at = None;
    breaks_on_equal = None;
    releases_status = None;
    needs_status = None;
    needs_health_below = None;
    charges = None;
    triggers = None;
    attack_timing = None;
    hit_delay = None;
    fallback_clip = None;
    clamp_cursor = None;
    vfx = None
  }
;;

(* Minimal valid color *)
let minimal_color = { Data.Common_t.r = 0.0; g = 0.0; b = 0.0; a = 1.0 }

(* Minimal valid stat_affix *)
let minimal_stat_affix = { Data.Affix_t.stat = `Vit; value = minimal_float_range }

(* Minimal valid equipment *)
let minimal_equipment =
  { Data.Equipment_t.metadata = minimal_metadata;
    replaces = None;
    category = `Head;
    quality = `Common;
    icon_reference = minimal_entity_reference;
    purposes = [ `Guardian ];
    triggers = None;
    min_level = None;
    visual = None
  }
;;

let minimal_equipment_entity_definition : Data.Entity_t.entity_definition_internal =
  `Equipment
    { Data.Entity_t.owner = "ownr";
      entity_type = `Equipment;
      key = "MinimalEquipment";
      version = 1;
      id = "ownr:Equipment:MinimalEquipment:1";
      entity = minimal_equipment
    }
;;

(* Minimal valid skill book *)
let minimal_skill_book =
  { Data.Skill_book_t.metadata = minimal_metadata;
    quality = `Common;
    icon_reference = minimal_entity_reference;
    category = Some `Healing
  }
;;

let minimal_skill_book_entity_definition : Data.Entity_t.entity_definition_internal =
  `SkillBook
    { Data.Entity_t.owner = "ownr";
      entity_type = `SkillBook;
      key = "MinimalSkillBook";
      version = 1;
      id = "ownr:SkillBook:MinimalSkillBook:1";
      entity = minimal_skill_book
    }
;;

(* Minimal valid weapon class *)
let minimal_weapon_class =
  { Data.Weapon_class_t.metadata = minimal_metadata;
    categories = [ `OneHandSword ]
  }
;;

let minimal_weapon_class_entity_definition : Data.Entity_t.entity_definition_internal =
  `WeaponClass
    { Data.Entity_t.owner = "ownr";
      entity_type = `WeaponClass;
      key = "MinimalWeaponClass";
      version = 1;
      id = "ownr:WeaponClass:MinimalWeaponClass:1";
      entity = minimal_weapon_class
    }
;;

(* Minimal armour rules: no job, no purpose *)
let minimal_rarity_sizes : Data.Balance_t.rarity_sizes =
  { common = 0.0; uncommon = 0.0; rare = 0.0; epic = 0.0; legendary = 0.0 }
;;

let minimal_rarity_counts : Data.Balance_t.rarity_counts =
  { common = minimal_int_range;
    uncommon = minimal_int_range;
    rare = minimal_int_range;
    epic = minimal_int_range;
    legendary = minimal_int_range
  }
;;

let minimal_armour_rules : Data.Balance_t.armour_rules =
  { jobs = [];
    armor = minimal_rarity_sizes;
    primary = minimal_rarity_sizes;
    extra_lines = minimal_rarity_counts;
    line_sizes = [];
    purposes = []
  }
;;

(* The shipped progression and threat numbers (#38) *)
let minimal_progression : Data.Balance_t.progression =
  { kill_xp = 25.0;
    kill_xp_level_step = 0.1;
    kill_xp_floor = 0.1;
    points_per_level = 3;
    health_per_level = 3.0;
    default_xp_chart = { base = 100; increment = 50.0; growth = 1.25 };
    skill_defaults =
      { power_per_level = 0.05; cooldown_per_level = 0.01; cooldown_per_level_max = 0.1; scaling_levels = 10 }
  }
;;

let minimal_threat : Data.Balance_t.threat =
  { damage = 1.0; heal = 1.15; threat = 5.0; mana = 0.1; timeout_secs = 10.0; boss_fight_secs = 30.0;
    taunt_lead = 1.1; search_secs = 5.0 }
;;

(* A reference of [kind] to the minimal entity of that kind ("ownr:<Kind>:Minimal<Kind>:1") *)
let minimal_ref (entity_type : Data.Common_t.entity_type) kind : Data.Common_t.entity_reference =
  let key = "Minimal" ^ kind in
  { owner = "ownr"; entity_type; key; version = 1; id = Printf.sprintf "ownr:%s:%s:1" kind key }
;;

let minimal_loot : Data.Balance_t.loot =
  { skill_book_chance = 0.05;
    pick_options = 3;
    loot_range = 3.0;
    personal_book = minimal_ref `SkillBook "SkillBook";
    reward_table = minimal_ref `DropTable "DropTable";
    gear_table = minimal_ref `DropTable "DropTable";
    reward_book_quality = `Rare;
    raise_cap = `Rare
  }
;;

let minimal_survival : Data.Balance_t.survival =
  { flask = { charges = 3; heal_fraction = 0.4; heal_secs = 2.0; cooldown_secs = 10.0 };
    revive = { channel_secs = 6.0; mana_fraction = 0.4; cost_fraction = 0.5; range = 3.0 };
    globe = { lifetime_secs = 20.0; touch_radius = 1.2 }
  }
;;

let minimal_combat : Data.Balance_t.combat =
  { mitigation = { cap = 0.7; decay = 0.01 };
    level_difference = { damage_step = 0.03; damage_limit = 0.3 };
    attack_speed = { min = 0.25; max = 4.0 };
    diminishing = { window_secs = 15.0; steps = [1.0; 0.5; 0.25]; boss_scale = 0.5 };
    traps_out = 3
  }
;;

(* Minimal valid balance *)
(* The delirium block names the minimal quest, which a stage must bind for the dataset check *)
let minimal_delirium : Data.Balance_t.delirium =
  { quest = { owner = "ownr"; entity_type = `Quest; key = "MinimalQuest"; version = 1; id = "ownr:Quest:MinimalQuest:1" };
    chance_per_point = 0.15;
    max_chance = 0.75;
    strong_points = 3;
    shrine =
      { gold_base = 30;
        gold_per_quest = 20;
        reward_chance = 0.4;
        delirium_chance = 0.3;
        delirium_points = 1;
        boon_chance = 0.5;
        place_chance = 0.5;
        toll = minimal_ref `Status "Status";
        boon = minimal_ref `Status "Status"
      }
  }
;;

let minimal_director_pacing =
  { Data.Balance_t.minutes_per_level = 8.;
    early_levels = 2;
    level_slowdown = 1.25;
    credit_step = 0.5;
    credits_per_level = 0.15;
    cost_unit = 10.;
    wave_max = 5;
    wave_gap_min_seconds = 20;
    wave_gap_max_seconds = 40;
    cap_base = 6;
    cap_per_member = 2;
    wave_grace_seconds = 120;
    wave_area_radius = 6.;
    pack_spread = 2.
  }
;;

(* The hero's look options: one of each layer, the bare look *)
let minimal_hero_look : Data.Balance_t.hero_look =
  { hairs = [ "hair.bald" ];
    beards = [ { key = "beard.none"; bodies = [ `Male; `Female ] } ];
    skins = [ { key = "skin.fair"; haircolors = [ "haircolor.brown" ] } ];
    bare = { hair = "hair.bald"; beard = "beard.none"; skin = "skin.fair"; haircolor = "haircolor.brown" }
  }
;;

(* The Mire's gloom *)
let minimal_gloom : Data.Stage_t.gloom =
  { levels = 10.;
    gain_seconds = 0.8;
    clear_seconds = 0.5;
    sight_far = 24.;
    sight_near = 2.5;
    sight_soft = 1.;
    shade_max = 1.;
    hide_shade = 0.95
  }
;;

(* The shipped light looks: the four a quest can name, each once *)
let minimal_light_looks : Data.Balance_t.light_look_def list =
  let look look ~moon ~ambient ~lamps ~moon_colour ~ambient_colour ~sun ?sky ?(dark = false) ?gloom () =
    { Data.Balance_t.look; moon; ambient; lamps; moon_colour; ambient_colour; sun; sky; dark; gloom }
  in
  [ look `Sunset ~moon:0.8 ~ambient:0.85 ~lamps:1.75 ~moon_colour:(1.0, 0.80, 0.58)
      ~ambient_colour:(0.50, 0.52, 0.56) ~sun:(18., 20.) ();
    look `Dusk ~moon:0.4 ~ambient:0.8 ~lamps:3.0 ~moon_colour:(0.90, 0.50, 0.34)
      ~ambient_colour:(0.38, 0.43, 0.62) ~sun:(8., 20.) ~sky:(0.075, 0.106, 0.220) ();
    look `Lamplit ~moon:0.5 ~ambient:(4. /. 9.) ~lamps:4.5 ~moon_colour:(0.55, 0.65, 0.95)
      ~ambient_colour:(0.30, 0.38, 0.62) ~sun:(50., 26.) ~sky:(0.075, 0.106, 0.220) ();
    look `Night ~moon:0.3 ~ambient:(1. /. 3.) ~lamps:1.0 ~moon_colour:(0.55, 0.65, 0.95)
      ~ambient_colour:(0.20, 0.28, 0.55) ~sun:(50., 26.) ~sky:(0.030, 0.042, 0.090) ~dark:true
      ~gloom:minimal_gloom ()
  ]
;;

let minimal_balance =
  { Data.Balance_t.metadata = minimal_metadata;
    projectile_absorbed_fx = None;
    player_character = minimal_ref `Character "Character";
    starting_stage = minimal_ref `Stage "Stage";
    nest_speed_per_level = 0.33;
    director = minimal_director_pacing;
    priority_add_max_health = None;
    ward_factions = None;
    faction_relations = [];
    party_health = 1.0;
    party_damage = 1.0;
    party_mana = 1.0;
    monster_health = 1.0;
    monster_damage = 1.0;
    monster_mana = 1.0;
    monster_health_growth = 1.0;
    monster_damage_growth = 1.0;
    block_taken = 0.5;
    armour = minimal_armour_rules;
    prefix =
      { families =
          List.map
            (fun kind : Data.Balance_t.prefix_family ->
              { kind;
                name = "Test";
                weapon_triggers = [];
                step_triggers = [];
                armour_lines = [];
                weapon_text = "Test.";
                armour_text = "Test."
              })
            [ `Physical; `Fire; `Frost; `Arcane; `Poison; `Holy; `Nature; `Void ];
        chance = minimal_rarity_sizes;
        synergy = { per_piece = 0.; steps = [] };
        epic_lines = [] };
    passives = [];
    progression = minimal_progression;
    delirium = minimal_delirium;
    threat = minimal_threat;
    loot = minimal_loot;
    personal = { oath_broken = { status = minimal_ref `Status "Status"; durations = [] } };
    elite =
      { chance = 0.25;
        min_group = 2;
        health = 3.5;
        damage = 1.75;
        buffs = [ minimal_ref `Status "Status" ]
      };
    survival = minimal_survival;
    combat = minimal_combat;
    hero_look = minimal_hero_look;
    quest_rules = { light_secs = 1.5; smother_radius = 2.5; post_range = 10.0; lead_clearance = 3.0 };
    interact =
      { margin = 1.5;
        lamp_reach = 2.0;
        shrine_reach = 2.0;
        lever_reach = 2.0;
        chest_reach = 2.0;
        portal_range = 5.0;
        board_range = 6.0
      };
    reference_hit = { mean_base = 2.930782502516502; mean_ratio = 0.08701501131312411 };
    light_looks = minimal_light_looks
  }
;;

let minimal_balance_entity_definition : Data.Entity_t.entity_definition_internal =
  `Balance
    { Data.Entity_t.owner = "ownr";
      entity_type = `Balance;
      key = "Global";
      version = 1;
      id = "ownr:Balance:Global:1";
      entity = minimal_balance
    }
;;

(* A balance whose faction relations are the shipped ones toward the party: the monster factions are hostile
   to the Adventurers, the Folk friendly *)
let party_balance_entity_definition : Data.Entity_t.entity_definition_internal =
  let pair b relation = { Data.Balance_t.a = `Adventurers; b; relation } in
  `Balance
    { Data.Entity_t.owner = "ownr";
      entity_type = `Balance;
      key = "Global";
      version = 1;
      id = "ownr:Balance:Global:1";
      entity =
        { minimal_balance with
          faction_relations =
            [ pair `Folk `Friendly;
              pair `Wilds `Hostile;
              pair `Slimes `Hostile;
              pair `Crypt `Hostile;
              pair `Bandits `Hostile
            ]
        }
    }
;;

(* Minimal valid personal quest *)
let minimal_personal_quest =
  { Data.Personal_quest_t.metadata = minimal_metadata;
    goal = { kind = `DefeatMonsters; count = 4; growth = None };
    rewards =
      [ { kind = `WeaponCache;
          weight = None;
          weapons =
            Some (List.init 3 (fun _ -> { minimal_entity_reference with Data.Common_t.entity_type = `Weapon }));
          gold = None;
          text = Some "a weapon";
          min_quality = None
        }
      ];
    goal_text = "Defeat {count} monsters";
    oath = None
  }
;;

let minimal_personal_quest_entity_definition : Data.Entity_t.entity_definition_internal =
  `PersonalQuest
    { Data.Entity_t.owner = "ownr";
      entity_type = `PersonalQuest;
      key = "First";
      version = 1;
      id = "ownr:PersonalQuest:First:1";
      entity = minimal_personal_quest
    }
;;

(* Minimal valid pack trait *)
let minimal_pack_trait =
  { Data.Pack_trait_t.metadata = minimal_metadata;
    glyph = `Eye;
    multipliers = None;
    renew = None;
    below_health = None;
    hunts_healers = Some true
  }
;;

let minimal_pack_trait_entity_definition : Data.Entity_t.entity_definition_internal =
  `PackTrait
    { Data.Entity_t.owner = "ownr";
      entity_type = `PackTrait;
      key = "Hunters";
      version = 1;
      id = "ownr:PackTrait:Hunters:1";
      entity = minimal_pack_trait
    }
;;

(* Minimal valid curse: one rank that raises the run's rate *)
let minimal_curse =
  { Data.Curse_t.metadata = minimal_metadata;
    order = 0;
    ranks =
      [ { rate = Some 1.25;
          extra_adds = None;
          affixes = None;
          gold_multiplier = None;
          pack_traits = None;
          healing_multiplier = None;
          price_multiplier = None;
          shells = None;
          shell_status = None;
          volatile = None;
          bomb = None
        }
      ];
    bomb_look = None
  }
;;

let minimal_curse_entity_definition : Data.Entity_t.entity_definition_internal =
  `Curse
    { Data.Entity_t.owner = "ownr";
      entity_type = `Curse;
      key = "Restless";
      version = 1;
      id = "ownr:Curse:Restless:1";
      entity = minimal_curse
    }
;;

(* Minimal valid room prefab *)
let minimal_room_prefab =
  { Data.Room_prefab_t.metadata = minimal_metadata;
    generator = `Crypt;
    prefab_id = "crypt.minimal_room";
    size = { Data.Generator_t.x = 18.0; z = 18.0 };
    door_band = 2.0;
    obstacles = None;
    slots = [ { Data.Room_prefab_t.slot = `Shrine; x = 0.0; z = 0.0; area = None } ]
  }
;;

let minimal_room_prefab_entity_definition : Data.Entity_t.entity_definition_internal =
  `RoomPrefab
    { Data.Entity_t.owner = "ownr";
      entity_type = `RoomPrefab;
      key = "MinimalRoomPrefab";
      version = 1;
      id = "ownr:RoomPrefab:MinimalRoomPrefab:1";
      entity = minimal_room_prefab
    }
;;

(* Minimal valid achievement: a lifetime kill counter with no reward *)
let minimal_achievement =
  { Data.Achievement_t.metadata = minimal_metadata;
    hidden = false;
    condition =
      `Stat
        { Data.Achievement_t.condition_type = `Stat;
          key = "kills";
          subject = None;
          subject_tag = None;
          op = `Ge;
          value = 1;
          scope = `Lifetime
        };
    rewards = []
  }
;;

let minimal_achievement_entity_definition : Data.Entity_t.entity_definition_internal =
  `Achievement
    { Data.Entity_t.owner = "ownr";
      entity_type = `Achievement;
      key = "MinimalAchievement";
      version = 1;
      id = "ownr:Achievement:MinimalAchievement:1";
      entity = minimal_achievement
    }
;;

(* Minimal valid status *)
let minimal_status =
  { Data.Status_t.metadata = minimal_metadata;
    icon_glyph = None;
    icon_harmful = None;
    ai_value = None;
    mechanic = `StatChange { Data.Status_t.mechanic_type = `StatChange; stat = `Vit };
    stack = { Data.Status_t.size = 1; scaling_strategy = `Additive; full_stack = None; accumulate = None; renews = None; magnitudes = None; decay = None };
    escape_alone = None;
    break_burst = None;
    way_out = None;
    triggers = None;
    patches = None;
    vfx = None;
    apply_sound = None;
    hold_sound = None;
    end_sound = None;
    enrage_badge = None;
    keeps_through_death = None;
    kind = None;
    cannot_be_cleansed = None;
    target_health_share = None; fixed_strength = None;
    passive_strength = None;
    duration = None; death_casts = None }
;;

let minimal_status_entity_definition : Data.Entity_t.entity_definition_internal =
  `Status
    { Data.Entity_t.owner = "ownr";
      entity_type = `Status;
      key = "MinimalStatus";
      version = 1;
      id = "ownr:Status:MinimalStatus:1";
      entity = minimal_status
    }
;;

(* Minimal valid weapon_entity_definition wrapped in entity_definition_internal *)
let minimal_weapon_entity_definition : Data.Entity_t.entity_definition_internal =
  `Weapon
    { Data.Entity_t.owner = "ownr";
      entity_type = `Weapon;
      key = "RustySword";
      version = 1;
      id = "ownr:Weapon:RustySword:1";
      entity = minimal_weapon
    }
;;

(* Minimal valid skill_entity_definition wrapped in entity_definition_internal *)
let minimal_skill_entity_definition : Data.Entity_t.entity_definition_internal =
  `Skill
    { Data.Entity_t.owner = "ownr";
      entity_type = `Skill;
      key = "MinimalSkill";
      version = 1;
      id = "ownr:Skill:MinimalSkill:1";
      entity = minimal_skill
    }
;;

(* Minimal valid character *)
let minimal_vector3 = { Data.Common_t.x = 0.0; y = 0.0; z = 0.0 }

let minimal_stat_sheet =
  { Data.Stat_t.vit = 1;
    str = 1;
    _int = 1;
    dex = 1;
    armor = 1.0;
    magic_resist = 1.0;
    health = 1.0;
    mana = 1.0;
    damage_taken_modifier = 0.0;
    damage_modifier = 0.0;
    movement_speed = 0.0;
    movement_speed_modifier = 0.0;
    attack_speed = 0.0;
    attack_power = 0.0;
    ability_power = 0.0;
    critical_chance = 0.0;
    critical_damage = 0.0;
    cooldown_reduction = 0.0;
    dodge_chance = 0.0;
    mana_regen = 0.0;
    health_regen = 0.0;
    experience_modifier = 0.0;
    gold_modifier = 0.0;
    life_steal = 0.0;
    health_modifier = 1.0;
    health_globe_chance = None;
    block_chance = None
  }
;;

let minimal_character =
  { Data.Character_t.metadata = minimal_metadata;
    character_type = `Adventurer;
    variant = None;
    body_radius = None;
    closed = None;
    summon_uses_own_faction = None;
    faction = None;
    vision_range = 1.0;
    auto_attack = Some minimal_entity_reference;
    skills = [];
    stat_sheet = minimal_stat_sheet;
    drop_table = minimal_entity_reference;
    step_body = None;
    hurt_sound = None;
    death_sound = None;
    female_hurt_sound = None;
    female_death_sound = None;
    aggro_sound = None;
    attack_sound = None;
    leave_sound = None;
    call_sound = None;
    xp_chart = None;
    enrage = None;
    hunts_healers = None;
    hit_and_run = None;
    swims = None;
    lurks = None;
    starting_equipment = None;
    starting_weapons = None;
    first_personal_quest = None;
    personal_quests = None;
    level = None;
    damage_growth = None;
    health_growth = None;
    level_growth = None;
    rank = None;
    nest = None;
    goo_splash_at = None;
    structure = None;
    ambient = None;
    skittish = None;
    director_cost = None;
    body_rig = None;
    include_player_kit = None;
    always_show_mana = None;
    model_family = None;
    model_key = None;
    visual_layers = None;
    carried_prop = None;
    kill_xp_share = None; rota = None; lamp_hunt = None; division = None; rooted = None; own_room_only = None; at_casters = None }
;;

let minimal_character_entity_definition : Data.Entity_t.entity_definition_internal =
  `Character
    { Data.Entity_t.owner = "ownr";
      entity_type = `Character;
      key = "MinimalCharacter";
      version = 1;
      id = "ownr:Character:MinimalCharacter:1";
      entity = minimal_character
    }
;;

(* Minimal valid model *)
let minimal_transform =
  { Data.Common_t.position = { x = 0.0; y = 0.0; z = 0.0 };
    rotation = { x = 0.0; y = 0.0; z = 0.0 };
    scale = { x = 1.0; y = 1.0; z = 1.0 }
  }
;;

let minimal_model =
  { Data.Model_t.path = "model/minimal.glb";
    transform = minimal_transform
  }
;;

let minimal_model_entity_definition : Data.Entity_t.entity_definition_internal =
  `Model
    { Data.Entity_t.owner = "ownr";
      entity_type = `Model;
      key = "MinimalModel";
      version = 1;
      id = "ownr:Model:MinimalModel:1";
      entity = minimal_model
    }
;;

(* Minimal valid image *)
let minimal_size = { Data.Common_t.width = 1; height = 1 }

let minimal_image =
  { Data.Image_t.image_type = `Texture; path = "image/minimal.png"; size = minimal_size }
;;

let minimal_image_entity_definition : Data.Entity_t.entity_definition_internal =
  `Image
    { Data.Entity_t.owner = "ownr";
      entity_type = `Image;
      key = "MinimalImage";
      version = 1;
      id = "ownr:Image:MinimalImage:1";
      entity = minimal_image
    }
;;

(* Minimal valid stat *)
let minimal_stat =
  { Data.Stat_t.metadata = minimal_metadata;
    stat_type = `Vit;
    color = minimal_color;
    clamp = None;
    conversions = None;
    display = { format = `Flat; decimals = 0; unit = ""; lower_is_better = false; label = None; scale = None }
  }
;;

let minimal_stat_entity_definition : Data.Entity_t.entity_definition_internal =
  `Stat
    { Data.Entity_t.owner = "ownr";
      entity_type = `Stat;
      key = "MinimalStat";
      version = 1;
      id = "ownr:Stat:MinimalStat:1";
      entity = minimal_stat
    }
;;

(* Minimal valid quality *)
let minimal_quality =
  { Data.Quality_t.metadata = minimal_metadata;
    quality_type = `Common;
    color = minimal_color
  }
;;

let minimal_quality_entity_definition : Data.Entity_t.entity_definition_internal =
  `Quality
    { Data.Entity_t.owner = "ownr";
      entity_type = `Quality;
      key = "MinimalQuality";
      version = 1;
      id = "ownr:Quality:MinimalQuality:1";
      entity = minimal_quality
    }
;;

(* Minimal valid audio_clip *)
let minimal_audio_clip =
  { Data.Audio_t.path = "audio/minimal.mp3"; relative_volume = 1.0 }
;;

let minimal_audio_clip_entity_definition : Data.Entity_t.entity_definition_internal =
  `AudioClip
    { Data.Entity_t.owner = "ownr";
      entity_type = `AudioClip;
      key = "MinimalAudioClip";
      version = 1;
      id = "ownr:AudioClip:MinimalAudioClip:1";
      entity = minimal_audio_clip
    }
;;

(* Minimal valid sound *)
let minimal_sound =
  { Data.Audio_t.audio_references = [ minimal_entity_reference ];
    spatial_blend = 0.0;
    volume = 1.0;
    family = None;
    pack_sample = None;
    kind_sounds = None
  }
;;

let minimal_sound_entity_definition : Data.Entity_t.entity_definition_internal =
  `Sound
    { Data.Entity_t.owner = "ownr";
      entity_type = `Sound;
      key = "MinimalSound";
      version = 1;
      id = "ownr:Sound:MinimalSound:1";
      entity = minimal_sound
    }
;;

(* Minimal valid drop_table *)
let minimal_gold_rule : Data.Drop_t.gold_rule =
  { Data.Drop_t.chance = 0.5; amount = minimal_int_range }
;;

let minimal_drop_table =
  { Data.Drop_t.metadata = minimal_metadata;
    gold =
      Some
        { Data.Drop_t.per_level = None;
          normal = minimal_gold_rule;
          strong = minimal_gold_rule;
          boss = minimal_gold_rule
        };
    equipment_drops = [];
    weapon_drops = [];
    skill_book_drops = [];
    rarity_curve = None;
    guarantees = None;
    item_chances = None;
    party_scaling = None
  }
;;

let minimal_drop_table_entity_definition : Data.Entity_t.entity_definition_internal =
  `DropTable
    { Data.Entity_t.owner = "ownr";
      entity_type = `DropTable;
      key = "MinimalDropTable";
      version = 1;
      id = "ownr:DropTable:MinimalDropTable:1";
      entity = minimal_drop_table
    }
;;

let minimal_projectile_model =
  { Data.Projectile_t.model_type = `Pebble
  }
;;

(* Minimal valid projectile *)
let minimal_projectile_homing =
  { Data.Projectile_t.metadata = minimal_metadata;
    projectile_type = `Homing;
    model = minimal_projectile_model;
    lifetime = 5.0;
    spawn_offset = minimal_vector3;
    max_hit_count = 1;
    on_impact = [];
    on_end = [];
    vfx = None;
    speed = 10.0;
    rotation_speed = 180.0;
    radius = 0.25
  }
;;

let minimal_projectile_internal : Data.Projectile_t.projectile_internal =
  `Homing minimal_projectile_homing
;;

let minimal_projectile_entity_definition : Data.Entity_t.entity_definition_internal =
  `Projectile
    { Data.Entity_t.owner = "ownr";
      entity_type = `Projectile;
      key = "MinimalProjectile";
      version = 1;
      id = "ownr:Projectile:MinimalProjectile:1";
      entity = minimal_projectile_internal
    }
;;

(* Minimal valid projectile_spawn_position *)
let minimal_projectile_spawn_position =
  { Data.Skill_t.position_type = `Character;
    position = minimal_vector3;
    offset = minimal_vector3
  }
;;

(* Skill with projectile action node - for testing projectile spawning *)
let skill_with_projectile =
  let open Data.Skill_v in
  let open Data.Requirement_v in
  let minimal_requirement_eval =
    create_requirement_evaluation ~operator:`All ~requirements:[] ()
  in
  let projectile_ref =
    { Data.Common_t.owner = "ownr";
      entity_type = `Projectile;
      key = "MinimalProjectile";
      version = 1;
      id = "ownr:Projectile:MinimalProjectile:1"
    }
  in
  let projectile_node =
    `Projectile
      (create_skill_action_projectile_node
         ~skill_action_node_type:`Projectile
         ~name:"spawn_projectile"
         ~projectile:projectile_ref
         ~spawn_position:minimal_projectile_spawn_position
         ~direction:minimal_vector3
         ())
  in
  let execution_root =
    create_skill_action_requirement_node
      ~skill_action_node_type:`Requirement
      ~name:"root"
      ~requirements:minimal_requirement_eval
      ~child:projectile_node
      ()
  in
  { Data.Skill_t.metadata = minimal_metadata;
    icon_glyph = None;
    icon_element = None;
    heal_role = None;
    revive_as_heal = None;
    fizzle_on_move_failure = None;
    charge = None;
    quality = `Common;
    icon_reference = minimal_entity_reference;
    categories = [ `Offense ];
    cost = { Data.Skill_t.mana = 10 };
    cooldown = 2.0;
    target_type = `Enemy;
    kind = `Physical;
    execution_root;
    cast_distance = { Data.Skill_t.max = 0.0 };
    experience = None;
    walk_while_casting = None;
    cancels_cast = None;
    channel = None;
    interruptible = None;
    breaks_at = None;
    breaks_on_equal = None;
    releases_status = None;
    needs_status = None;
    needs_health_below = None;
    charges = None;
    triggers = None;
    attack_timing = None;
    hit_delay = None;
    fallback_clip = None;
    clamp_cursor = None;
    vfx = None
  }
;;

let skill_with_projectile_entity_definition : Data.Entity_t.entity_definition_internal =
  `Skill
    { Data.Entity_t.owner = "ownr";
      entity_type = `Skill;
      key = "ProjectileSkill";
      version = 1;
      id = "ownr:Skill:ProjectileSkill:1";
      entity = skill_with_projectile
    }
;;

(* Minimal valid quest difficulty *)
let minimal_quest_difficulty =
  { Data.Quest_t.metadata = minimal_metadata;
    difficulty_type = `Normal;
    color = minimal_color;
    tier = None
  }
;;

let minimal_quest_difficulty_entity_definition : Data.Entity_t.entity_definition_internal =
  `QuestDifficulty
    { Data.Entity_t.owner = "ownr";
      entity_type = `QuestDifficulty;
      key = "Normal";
      version = 1;
      id = "ownr:QuestDifficulty:Normal:1";
      entity = minimal_quest_difficulty
    }
;;

let minimal_quest_difficulty_reference =
  { Data.Common_t.owner = "ownr";
    entity_type = `QuestDifficulty;
    key = "Normal";
    version = 1;
    id = "ownr:QuestDifficulty:Normal:1"
  }
;;

(* Minimal valid quest: a single teleport objective *)
let minimal_stage_reference =
  { Data.Common_t.owner = "ownr";
    entity_type = `Stage;
    key = "MinimalStage";
    version = 1;
    id = "ownr:Stage:MinimalStage:1"
  }
;;

let minimal_quest_objective_node =
  { Data.Quest_t.node_type = `Objective;
    id = 0;
    name = "teleport";
    metadata = minimal_metadata;
    is_optional = false;
    condition = `Teleport { Data.Quest_t.condition_type = `Teleport }
  }
;;

let minimal_quest =
  { Data.Quest_t.metadata = minimal_metadata;
    origin = `QuestBoard;
    difficulty = minimal_quest_difficulty_reference;
    stage = minimal_stage_reference;
    root = `Objective minimal_quest_objective_node;
    achievement_on_complete = `None;
    required_achievements = [ `None ];
    ends_run = None;
    reward_gold = None
  }
;;

let minimal_quest_entity_definition : Data.Entity_t.entity_definition_internal =
  `Quest
    { Data.Entity_t.owner = "ownr";
      entity_type = `Quest;
      key = "MinimalQuest";
      version = 1;
      id = "ownr:Quest:MinimalQuest:1";
      entity = minimal_quest
    }
;;

(* Quest exercising spawn actions for reference extraction tests *)
let minimal_character_reference =
  { Data.Common_t.owner = "ownr";
    entity_type = `Character;
    key = "MinimalCharacter";
    version = 1;
    id = "ownr:Character:MinimalCharacter:1"
  }
;;

let minimal_spawn_anchor_reference =
  { Data.Common_t.owner = "ownr";
    entity_type = `Anchor;
    key = "MinimalSpawnAnchor";
    version = 1;
    id = "ownr:Anchor:MinimalSpawnAnchor:1"
  }
;;

let minimal_spawn =
  { Data.Spawn_t.spawn_count = 1;
    character = minimal_character_reference;
    anchor = minimal_spawn_anchor_reference;
    target_adventurer_on_spawn = true;
    tier_adds = None;
    assault = None
  }
;;

let quest_with_spawns =
  let spawn_action =
    `Action
      { Data.Quest_t.node_type = `Action;
        id = 1;
        name = "spawn_boss";
        action = `Spawn { Data.Quest_t.action_type = `Spawn; spawn = minimal_spawn }
      }
  in
  let objective = `Objective { minimal_quest_objective_node with Data.Quest_t.id = 2 } in
  let root =
    `Sequence
      { Data.Quest_t.node_type = `Sequence;
        id = 0;
        name = "root";
            children = [ spawn_action; objective ]
      }
  in
  { minimal_quest with root }
;;

let quest_with_spawns_entity_definition : Data.Entity_t.entity_definition_internal =
  `Quest
    { Data.Entity_t.owner = "ownr";
      entity_type = `Quest;
      key = "SpawnQuest";
      version = 1;
      id = "ownr:Quest:SpawnQuest:1";
      entity = quest_with_spawns
    }
;;

(* Minimal valid anchor *)
let minimal_transform =
  { Data.Common_t.position = minimal_vector3;
    rotation = minimal_vector3;
    scale = minimal_vector3
  }
;;

let minimal_anchor_zone =
  { Data.Anchor_t.anchor_type = `Zone;
    completion_cue = None;
    body = None;
    metadata = minimal_metadata;
    transform = minimal_transform;
    binding = None;
    models = None;
    radius = 3.0;
    color = minimal_color
  }
;;

let minimal_anchor_internal : Data.Anchor_t.anchor_internal = `Zone minimal_anchor_zone

(* A merchant whose shop is kept by [keeper] *)
let minimal_anchor_merchant keeper : Data.Anchor_t.anchor_merchant =
  let weights : Data.Drop_t.rarity_weights =
    { common = 1; uncommon = 0; rare = 0; epic = 0; legendary = 0 }
  in
  { anchor_type = `Merchant;
    body = None;
    metadata = minimal_metadata;
    transform = minimal_transform;
    model = "Cart";
    keeper;
    prices = { common = 1; uncommon = 1; rare = 1; epic = 1; legendary = 1 };
    sell_fraction = 0.2;
    commission_price = 1;
    stock = { size = 1; rarity = weights; kinds = { equipment = 1; weapon = 1 } };
    showcase = { rarity = weights };
    grateful = { extra_stock = 2; discount = 0.1 }
  }
;;

let anchor_entity_definition anchor : Data.Entity_t.entity_definition_internal =
  `Anchor
    { Data.Entity_t.owner = "ownr";
      entity_type = `Anchor;
      key = "MinimalAnchor";
      version = 1;
      id = "ownr:Anchor:MinimalAnchor:1";
      entity = anchor
    }
;;

let minimal_anchor_entity_definition : Data.Entity_t.entity_definition_internal =
  `Anchor
    { Data.Entity_t.owner = "ownr";
      entity_type = `Anchor;
      key = "MinimalAnchor";
      version = 1;
      id = "ownr:Anchor:MinimalAnchor:1";
      entity = minimal_anchor_internal
    }
;;

let minimal_anchor_reference =
  { Data.Common_t.owner = "ownr";
    entity_type = `Anchor;
    key = "MinimalAnchor";
    version = 1;
    id = "ownr:Anchor:MinimalAnchor:1"
  }
;;

(* Minimal valid stage owning the minimal anchor *)
let minimal_stage =
  { Data.Stage_t.metadata = minimal_metadata;
    opens_lobby = None;
    scene_name = "Scenes/Minimal/Minimal";
    theme = `Forest;
    look = None;
    ambience = None;
    thumbnail_reference = None;
    anchors = [ minimal_anchor_reference ];
    quest = None;
    obstacles = None;
    ground = None;
    gates = None;
    decor = None;
    generator = None;
    walls_block_sight = None
  }
;;

let minimal_stage_entity_definition : Data.Entity_t.entity_definition_internal =
  `Stage
    { Data.Entity_t.owner = "ownr";
      entity_type = `Stage;
      key = "MinimalStage";
      version = 1;
      id = "ownr:Stage:MinimalStage:1";
      entity = minimal_stage
    }
;;

(* Add similar minimal entity_definition_internal values for other entity types as needed for parity tests *)
