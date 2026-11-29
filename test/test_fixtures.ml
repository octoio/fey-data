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
    base_stat_affixes = [];
    random_stat_affix_count = minimal_int_range;
    random_stat_affixes = [];
    basic_attack = None;
    model_anchor_set = minimal_model_anchor_set;
    min_level = None;
    weapon_class = None;
    visual = None;
    triggers = None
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
    quality = `Common;
    icon_reference = minimal_entity_reference;
    categories = [ `Offense ];
    cost = { Data.Skill_t.mana = 0 };
    cooldown = 0.0;
    target_type = `Enemy;
    execution_root = minimal_execution_root;
    cast_distance = { Data.Skill_t.max = 0.0 };
    indicators = [];
    experience = None;
    walk_while_casting = None;
    cancels_cast = None;
    channel = None;
    interruptible = None;
    needs_status = None;
    needs_health_below = None;
    charges = None;
    triggers = None;
    hit_delay = None;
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
    category = `Head;
    quality = `Common;
    icon_reference = minimal_entity_reference;
    base_stat_affixes = [];
    random_stat_affix_count = minimal_int_range;
    random_stat_affixes = [];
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
    categories = [ `OneHandSword ];
    animation_set = [ { slot = `BasicAttack; cue = `AttackSlash; variant = 0 } ]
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

(* Minimal valid balance *)
let minimal_balance =
  { Data.Balance_t.metadata = minimal_metadata;
    party_health = 1.0;
    party_damage = 1.0;
    party_mana = 1.0;
    monster_health = 1.0;
    monster_damage = 1.0;
    monster_mana = 1.0;
    monster_health_growth = 1.0;
    monster_damage_growth = 1.0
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
    mechanic = `StatChange { Data.Status_t.mechanic_type = `StatChange; stat = `Vit };
    stack = { Data.Status_t.size = 1; scaling_strategy = `Additive; full_stack = None; accumulate = None; magnitudes = None; decay = None };
    break_burst = None;
    triggers = None;
    vfx = None;
    keeps_through_death = None
  }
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
    health_globe_chance = None
  }
;;

let minimal_character =
  { Data.Character_t.metadata = minimal_metadata;
    character_type = `Adventurer;
    variant = None;
    body_radius = None;
    faction = None;
    pivot_offset = minimal_vector3;
    vision_range = 1.0;
    auto_attack = minimal_entity_reference;
    skills = [];
    stat_sheet = minimal_stat_sheet;
    drop_table = minimal_entity_reference;
    foot_step_sound = minimal_entity_reference;
    hit_sound = minimal_entity_reference;
    death_sound = None;
    xp_chart = None;
    enrage = None;
    hunts_healers = None;
    swims = None;
    lurks = None;
    starting_equipment = None;
    starting_weapons = None;
    first_personal_quest = None;
    personal_quests = None;
    level = None;
    level_growth = None;
    rank = None;
    nest = None;
    structure = None;
    ambient = None;
    skittish = None;
    director_cost = None;
    model_family = None;
    visual_layers = None
  }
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
    transform = minimal_transform;
    shadow_casting_mode = `Off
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

(* Minimal valid cursor *)
let minimal_vector2 = { Data.Common_t.x = 0.0; y = 0.0 }

let minimal_cursor =
  { Data.Cursor_t.cursor_type = `General;
    icon_reference = minimal_entity_reference;
    hot_spot = minimal_vector2
  }
;;

let minimal_cursor_entity_definition : Data.Entity_t.entity_definition_internal =
  `Cursor
    { Data.Entity_t.owner = "ownr";
      entity_type = `Cursor;
      key = "MinimalCursor";
      version = 1;
      id = "ownr:Cursor:MinimalCursor:1";
      entity = minimal_cursor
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
    color = minimal_color;
    text_color = minimal_color;
    text_over_color = minimal_color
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
    pack_sample = None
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

(* Minimal valid sound_bank *)
let minimal_sound_bank =
  { Data.Audio_t.hit_miss = minimal_entity_reference;
    item_received = minimal_entity_reference;
    gold_received = minimal_entity_reference;
    level_up = minimal_entity_reference;
    menu_open = minimal_entity_reference;
    menu_close = minimal_entity_reference;
    equipped = minimal_entity_reference;
    message = minimal_entity_reference
  }
;;

let minimal_sound_bank_entity_definition : Data.Entity_t.entity_definition_internal =
  `SoundBank
    { Data.Entity_t.owner = "ownr";
      entity_type = `SoundBank;
      key = "MinimalSoundBank";
      version = 1;
      id = "ownr:SoundBank:MinimalSoundBank:1";
      entity = minimal_sound_bank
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
          elite = minimal_gold_rule;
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

(* Minimal valid animation_source *)
let minimal_animation_source_internal =
  { Data.Animation_t.cue = `AttackGeneric;
    variant = 0;
    original_duration = 0.0;
    looping = false;
    requires_sheath_weapon = false
  }
;;

let minimal_animation_source_entity_definition : Data.Entity_t.entity_definition_internal =
  `AnimationSource
    { Data.Entity_t.owner = "ownr";
      entity_type = `AnimationSource;
      key = "MinimalAnimationSource";
      version = 1;
      id = "ownr:AnimationSource:MinimalAnimationSource:1";
      entity = minimal_animation_source_internal
    }
;;

(* Minimal valid animation *)
let minimal_animation =
  { Data.Animation_t.metadata = minimal_metadata; duration = 0.0; sources = [] }
;;

let minimal_animation_entity_definition : Data.Entity_t.entity_definition_internal =
  `Animation
    { Data.Entity_t.owner = "ownr";
      entity_type = `Animation;
      key = "MinimalAnimation";
      version = 1;
      id = "ownr:Animation:MinimalAnimation:1";
      entity = minimal_animation
    }
;;

(* Minimal valid projectile model *)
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
    rotation_speed = 180.0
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
    quality = `Common;
    icon_reference = minimal_entity_reference;
    categories = [ `Offense ];
    cost = { Data.Skill_t.mana = 10 };
    cooldown = 2.0;
    target_type = `Enemy;
    execution_root;
    cast_distance = { Data.Skill_t.max = 0.0 };
    indicators = [];
    experience = None;
    walk_while_casting = None;
    cancels_cast = None;
    channel = None;
    interruptible = None;
    needs_status = None;
    needs_health_below = None;
    charges = None;
    triggers = None;
    hit_delay = None;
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
    bonus_achievement = None;
    condition = `Teleport { Data.Quest_t.condition_type = `Teleport; stage = None }
  }
;;

let minimal_quest =
  { Data.Quest_t.metadata = minimal_metadata;
    origin = `QuestBoard;
    assignee = `Team;
    difficulty = minimal_quest_difficulty_reference;
    stage = minimal_stage_reference;
    root = `Objective minimal_quest_objective_node;
    is_repeatable = false;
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

(* Quest exercising spawn actions and spawn sequences - for reference extraction tests *)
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
  let spawn_sequence_action =
    `Action
      { Data.Quest_t.node_type = `Action;
        id = 3;
        name = "wave";
        action =
          `StartSpawnSequence
            { Data.Quest_t.action_type = `StartSpawnSequence;
              spawn_sequence =
                { Data.Spawn_t.duration = 10.0;
                  steps = [ { Data.Spawn_t.timing = 1.0; spawns = [ minimal_spawn ] } ]
                }
            }
      }
  in
  let root =
    `Sequence
      { Data.Quest_t.node_type = `Sequence;
        id = 0;
        name = "root";
        optional = None;
        bonus_achievement = None;
        children = [ spawn_action; objective; spawn_sequence_action ]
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
    metadata = minimal_metadata;
    transform = minimal_transform;
    binding = None;
    models = None;
    detection = `Overlap;
    radius = 3.0;
    color = minimal_color;
    show_vfx = true
  }
;;

let minimal_anchor_internal : Data.Anchor_t.anchor_internal = `Zone minimal_anchor_zone

(* A merchant whose outfit is [outfit] *)
let minimal_anchor_merchant outfit : Data.Anchor_t.anchor_merchant =
  let weights : Data.Drop_t.rarity_weights =
    { common = 1; uncommon = 0; rare = 0; epic = 0; legendary = 0 }
  in
  { anchor_type = `Merchant;
    metadata = minimal_metadata;
    transform = minimal_transform;
    binding = None;
    model = "Cart";
    outfit;
    prices = { common = 1; uncommon = 1; rare = 1; epic = 1; legendary = 1 };
    sell_fraction = 0.2;
    commission_price = 1;
    stock = { size = 1; rarity = weights; kinds = { equipment = 1; weapon = 1 } };
    showcase = { rarity = weights }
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
    scene_name = "Scenes/Minimal/Minimal";
    theme_color = minimal_color;
    theme = `Forest;
    thumbnail_reference = None;
    anchors = [ minimal_anchor_reference ];
    quest = None;
    obstacles = None;
    ground = None;
    gates = None;
    decor = None;
    generator = None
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
