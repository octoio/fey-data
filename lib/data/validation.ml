open Common_t

let int_min min (x : int) = min <= x
let int_max max x = (x : int) <= max
let int_between min max (x : int) = int_min min x && int_max max x
let float_min min (x : float) = min <= x
let float_max max (x : float) = x <= max
let float_nonnegative (x : float) = Float.is_finite x && x >= 0.
let float_positive (x : float) = Float.is_finite x && x > 0.

(* A share: above 0 and at most 1 *)
let float_share (x : float) = float_positive x && x <= 1.

(* An open share: above 0 and below 1 *)
let float_open_share (x : float) = float_positive x && x < 1.
let float_share_below_one (x : float) = x = 0. || float_open_share x

(* An XP chart whose every number is above 0 *)
let positive_xp_chart (c : xp_chart) = c.base >= 1 && float_positive c.increment && float_positive c.growth
let float_between min max (x : float) = float_min min x && float_max max x
let finite_if_some = Option.fold ~none:true ~some:(fun (x : float) -> Float.is_finite x)

(* A wedge turned by nothing is not turned *)
let turned_if_some = Option.fold ~none:true ~some:(fun x -> x <> 0. && float_between (-180.) 180. x)
let float_min_exclusive min (x : float) = Float.is_finite x && min < x
let string_starts_with prefix s = String.starts_with ~prefix s
let string_ends_with suffix s = String.ends_with ~suffix s
let string_max_length max s = String.length s <= max
let string_min_length min s = String.length s >= min

let string_min_length_if_some min (s : string option) = Option.fold ~none:true ~some:(string_min_length min) s
let string_length_between min max s = string_min_length min s && string_max_length max s

let validate_faction_relations relations =
  let pair relation =
    if relation.Balance_t.a = relation.b then None
    else Some (min relation.a relation.b, max relation.a relation.b)
  in
  let pairs = List.filter_map pair relations in
  List.length pairs = List.length relations
  && List.length (List.sort_uniq compare pairs) = List.length pairs
;;

(* Keys of one look layer: at least one, each named after the layer, none twice *)
let validate_layer_keys layer keys =
  keys <> []
  && List.for_all (string_starts_with (layer ^ ".")) keys
  && List.length (List.sort_uniq compare keys) = List.length keys
;;

let validate_hairs = validate_layer_keys "hair"
let validate_haircolors = validate_layer_keys "haircolor"

(* The hero's look options (fey-rs H202): no beard or skin named twice, the male body has a beard, and the bare look
   is made of known keys, its beard fitting the male body and its hair colour allowed on its skin *)
let validate_hero_look (look : Balance_t.hero_look) =
  let unique keys = List.length (List.sort_uniq compare keys) = List.length keys in
  let beard_keys = List.map (fun (b : Balance_t.hero_beard) -> b.key) look.beards in
  let skin_keys = List.map (fun (s : Balance_t.hero_skin) -> s.key) look.skins in
  let fits_male (b : Balance_t.hero_beard) = List.mem `Male b.bodies in
  let bare = look.bare in
  unique beard_keys
  && unique skin_keys
  && List.exists fits_male look.beards
  && List.mem bare.hair look.hairs
  && List.exists (fun (b : Balance_t.hero_beard) -> b.key = bare.beard && fits_male b) look.beards
  && List.exists
       (fun (s : Balance_t.hero_skin) -> s.key = bare.skin && List.mem bare.haircolor s.haircolors)
       look.skins
;;

(* The AttackSpeed limits: the lowest above 0 and below the highest *)
let validate_attack_speed (a : Balance_t.attack_speed) = float_positive a.min && Float.is_finite a.max && a.min < a.max

(* A colour as shares of red, green and blue, each within 0..1. *)
let colour_share ((r, g, b) : float * float * float) = List.for_all (float_between 0. 1.) [ r; g; b ]

let colour_share_if_some = function
  | None -> true
  | Some c -> colour_share c
;;

(* A sun over the horizon (elevation 0..90 degrees) turned at most half a turn either way. *)
let sun_angles ((elevation, turn) : float * float) = float_between 0. 90. elevation && float_between (-180.) 180. turn

(* The hero sees farther in no gloom than in the deepest (fey-rs H205 of #565). *)
let validate_gloom (g : Stage_t.gloom) = g.sight_near <= g.sight_far

(* Each of the four light looks a quest can name is said once (fey-rs H205 of #565). *)
let validate_light_looks (defs : Balance_t.light_look_def list) =
  let looks = List.map (fun (d : Balance_t.light_look_def) -> d.look) defs in
  List.for_all (fun l -> List.length (List.filter (( = ) l) looks) = 1) [ `Sunset; `Dusk; `Lamplit; `Night ]
  && List.length looks = 4
;;

(* The gap between two waves is drawn between its two ends, so the shorter comes first. *)
let validate_director_pacing (p : Balance_t.director_pacing) = p.wave_gap_min_seconds <= p.wave_gap_max_seconds

(* Diminishing steps: at least one, each in [0, 1], none larger than the one before it *)
let validate_diminishing_steps steps =
  let rec non_increasing = function
    | a :: (b :: _ as rest) -> b <= a && non_increasing rest
    | _ -> true
  in
  steps <> [] && List.for_all (float_between 0. 1.) steps && non_increasing steps
;;

(* A tag is a '<' closed by a later '>': presentation markup (Unity rich text) has no place in game data *)
let string_has_tag s =
  match String.index_opt s '<' with
  | None -> false
  | Some open_at -> String.contains_from s open_at '>'
;;

let plain_text s = not (string_has_tag s)

(* The text of a quest Message: shown as written, so non-empty and without tags *)
let plain_message s = string_min_length 1 s && plain_text s

let plain_message_if_some (s : string option) = Option.fold ~none:true ~some:plain_message s

let vector3_between (min : vector3) (max : vector3) ({ x; y; z } : vector3) =
  float_between min.x max.x x
  && float_between min.y max.y y
  && float_between min.z max.z z
;;

let size_between
  { width = min_width; height = min_height }
  { width = max_width; height = max_height }
  { width; height }
  =
  int_between min_width max_width width && int_between min_height max_height height
;;

let data_file_exist_starting_with prefix path =
  string_starts_with prefix path
  && (Sys.file_exists @@ Filename.concat Config.Constants.media_folder path)
;;

let validate_file prefix extension path =
  data_file_exist_starting_with prefix path && string_ends_with extension path
;;

let float_range_between { min; max } { min = r_min; max = r_max } =
  min <= r_min && r_max <= max && r_min <= r_max
;;

let int_range_between
  ({ min; max } : int_range)
  ({ min = r_min; max = r_max } : int_range)
  =
  min <= r_min && r_max <= max && r_min <= r_max
;;

let list_min_length min l = List.length l >= min

(* Node ids name tree nodes in network records and must be unique within a quest *)
let rec collect_quest_node_ids (node : Quest_t.quest_node_internal) =
  match node with
  | `Sequence { id; children; _ } | `Parallel { id; children; _ }
    -> id :: List.concat_map collect_quest_node_ids children
  | `Protect { id; child; _ } -> id :: collect_quest_node_ids child
  | `Objective { id; _ } | `Action { id; _ } | `Wait { id; _ } -> [ id ]
;;

let validate_quest_node_ids (quest : Quest_t.quest) =
  let ids = collect_quest_node_ids quest.root in
  List.length ids = List.length (List.sort_uniq compare ids)
;;

(* Optional means "not needed for the Parallel above to complete", so a node may be optional only as a direct child
   of a Parallel. [optional] on an Objective is its [is_optional]. *)
let quest_node_flags (node : Quest_t.quest_node_internal) =
  match node with
  | `Protect { optional; bonus_achievement; _ }
  | `Wait { optional; bonus_achievement; _ } -> optional = Some true, bonus_achievement <> None
  | `Objective { is_optional; _ } -> is_optional, false
  | `Sequence _ | `Parallel _ -> false, false
  | `Action _ -> false, false
;;

let rec quest_optional_placement_ok ~in_parallel (node : Quest_t.quest_node_internal) =
  let optional, bonus = quest_node_flags node in
  ((not optional) || in_parallel)
  && ((not bonus) || optional)
  &&
  match node with
  | `Parallel { children; _ } ->
    List.for_all (quest_optional_placement_ok ~in_parallel:true) children
  | `Sequence { children; _ } ->
    List.for_all (quest_optional_placement_ok ~in_parallel:false) children
  | `Protect { child; _ } ->
    quest_optional_placement_ok ~in_parallel:false child
  | `Objective _ | `Action _ | `Wait _ -> true
;;

let validate_quest (quest : Quest_t.quest) =
  validate_quest_node_ids quest && quest_optional_placement_ok ~in_parallel:false quest.root
;;

(* The flanker's arrival status is the flanker's: no arrival without a flanker *)
let validate_start_drains (drains : Quest_t.quest_action_start_drains) =
  (Option.is_some drains.flanker || Option.is_none drains.flanker_arrives_under)
  && drains.warning_ticks > 0 && drains.quiet_ticks > 0
  && List.for_all (fun x -> Float.is_finite x && x > 0.)
       [ drains.wake_radius; drains.call_reach; drains.flank_reach; drains.flank_min_gap ]
;;

(* What a summon takes from its summoner: some of its Health, and a share of its weapon's blow *)
let summon_shares_ok ~health ~damage = float_positive health && float_min 0. damage

(* A controlled summon is steered for its lifetime, so it needs one; so do the ones in the doorways, which nobody
   steers, counts or aims. A group is there to be counted, so it has a name and a [max_alive]. The two shares of the
   summoner come together *)
let validate_summon_control (node : Skill_t.skill_action_summon_node) =
  let controlled = node.controlled = Some true in
  (match node.health_share, node.damage_share with
   | None, None -> true
   | Some health, Some damage -> summon_shares_ok ~health ~damage
   | Some _, None | None, Some _ -> false)
  &&
  Option.fold ~none:true ~some:(fun group -> group <> "" && Option.is_some node.max_alive) node.group
  &&
  if node.doorways = Some true
  then
    Option.is_some node.lifetime && (not controlled) && Option.is_none node.max_alive && Option.is_none node.along
  else (not controlled) || Option.is_some node.lifetime
;;

(* A dash or a retreat needs a length and a duration; the instant moves take none *)
let validate_move_node (node : Skill_t.skill_action_move_node) =
  match node.mode with
  | `Dash | `Retreat -> node.distance > 0. && node.duration > 0.
  | `Blink | `ShadowStep -> node.distance > 0. && node.duration = 0.
  | `Swap -> node.distance = 0. && node.duration = 0.
;;

(* A skillshot must be able to cover its range within its lifetime *)
let validate_projectile_straight (p : Projectile_t.projectile_straight) =
  let rec increasing previous = function
    | [] -> true
    | level :: rest -> level > previous && increasing level rest
  in
  increasing 0 p.extra_hits_from_levels && p.max_range /. p.speed <= p.lifetime +. 1e-9
;;

(* A lob must land before its lifetime runs out *)
let validate_projectile_arc (p : Projectile_t.projectile_arc) = p.flight_time <= p.lifetime

let cone_angle_if_some = Option.fold ~none:true ~some:(float_between 1. 180.)

(* A beam never ends by itself (its channel ends it): nodes at its end would never run. Only a line melts *)
let validate_projectile_beam (p : Projectile_t.projectile_beam) =
  p.on_end = [] && (Option.is_none p.angle || Option.is_none p.melts)
;;

(* A closing ring draws in, and like a beam never ends by itself *)
let validate_projectile_closing (p : Projectile_t.projectile_closing) = p.until < p.from

(* A ring of shots: two at least (one is a plain shot), few enough that a client keeps the mark of each *)
let validate_ring = function
  | Some n -> int_between 2 16 n
  | None -> true
;;

(* The shots of a node go round the caster at once or over the floor one by one, not both *)
let validate_projectile_node (n : Skill_t.skill_action_projectile_node) =
  Option.is_none n.ring || Option.is_none n.scatter
;;

(* A channel that costs nothing to hold ends by its duration *)
let validate_channel (c : Skill_t.skill_channel) = c.pulse_cost > 0 || Option.is_some c.duration

let validate_charges = function
  | Some n -> n >= 1
  | None -> true
;;

(* The status of an interrupt lands on the interrupted character: the Selected one, never a dispel *)
let validate_interrupt_node (n : Skill_t.skill_action_interrupt_node) =
  match n.on_interrupt with
  | None -> true
  | Some { target_mechanic = `Selected _; dispel; _ } -> dispel <> Some true
  | Some _ -> false
;;

(* A cleanse takes harm off allies or the caster, never off an enemy: its mechanic is Self, or it picks allies
   (an Ally target, and a Team mechanic only of allies) *)
let cleanse_aims_at_allies (n : Skill_t.skill_action_cleanse_node) =
  match n.target_mechanic with
  | `Self _ -> true
  | `Team { team; _ } -> team = `Ally && n.target = `Ally
  | `Selected _ | `Circle _ | `Rectangle _ | `Cone _ -> n.target = `Ally
;;

(* The Cleanse nodes of an action tree *)
let rec cleanse_nodes (node : Skill_t.skill_action_node_internal) =
  match node with
  | `Cleanse n -> [ n ]
  | `Sequence n -> List.concat_map cleanse_nodes n.children
  | `Parallel n -> List.concat_map cleanse_nodes n.children
  | `Requirement n -> cleanse_nodes n.child
  | `Trap n -> cleanse_nodes n.child
  | `Delay _ | `Animation _ | `Sound _ | `AttackVoice _ | `Hit _ | `Status _ | `Bubble _ | `Summon _ | `CallDrain _ | `Projectile _ | `Move _
  | `Interrupt _ | `Pull _ -> []
;;

(* A loop contributes its authored nodes once, independent of its repeat count. *)
let rec hit_nodes (node : Skill_t.skill_action_node_internal) =
  match node with
  | `Hit n -> [ n ]
  | `Sequence n -> List.concat_map hit_nodes n.children
  | `Parallel n -> List.concat_map hit_nodes n.children
  | `Requirement n -> hit_nodes n.child
  | `Trap n -> hit_nodes n.child
  | `Delay _ | `Animation _ | `Sound _ | `AttackVoice _ | `Status _ | `Bubble _ | `Summon _ | `CallDrain _ | `Projectile _ | `Move _ | `Interrupt _ | `Cleanse _ | `Pull _ -> []
;;

let has_hit p node = List.exists p (hit_nodes node)

(* Whether a hit of the action tree revives *)
let has_revive_hit = has_hit (fun n -> n.hit_effect.hit_type = `Revive)

(* Static timing check only. Sum sequence lengths, take the longest parallel
   branch, and round each duration separately as in fey_core::time. *)
let valid_attack_timing (skill : Skill_t.skill) =
  let root = skill.execution_root.child in
  let check first =
    let exception Invalid in
    (* Bound loop expansion by the scheduler's MAX_NODE_VISITS. *)
    let budget = ref 10000 and earliest = ref infinity and beats = ref [] in
    let f32 x = Int32.float_of_bits (Int32.bits_of_float x) in
    (* Keep sums exact past the precision of floats. The scheduler saturates
       at u64::MAX, which is not a usable clip time. *)
    let seconds tick =
      let t = if tick >= 0L then Int64.to_float tick
        else 0x1p63 +. Int64.to_float (Int64.logxor tick Int64.min_int)
      in
      f32 (f32 t /. 30.)
    in
    let spend () = decr budget; if !budget < 0 then raise Invalid in
    let advance at duration =
      if not (Float.is_finite duration) || duration < 0. then raise Invalid;
      let ticks = if duration = 0. then 0. else max 1. (ceil ((duration *. 30.) -. 1e-9)) in
      if ticks >= 0x1p64 then raise Invalid;
      let delta = if ticks < 0x1p63 then Int64.of_float ticks
        else Int64.logxor Int64.min_int (Int64.of_float (ticks -. 0x1p63))
      in
      let stop = Int64.add at delta in
      if stop = -1L || Int64.unsigned_compare stop at < 0 then raise Invalid;
      stop
    in
    let rec check_node depth repeated at (node : Skill_t.skill_action_node_internal) =
      if depth > 32 then raise Invalid;
      spend ();
      let group parallel loops children =
        let rec loop i start =
          if i >= loops then start
          else (
            spend ();
            let finish =
              List.fold_left
                (fun last child ->
                  let stop = check_node (depth + 1) (repeated || i > 0) (if parallel then start else last) child in
                  if Int64.unsigned_compare last stop > 0 then last else stop)
                start children
            in
            loop (i + 1) finish)
        in
        loop 0 at
      in
      match node with
      | `Sequence n -> group false n.loop n.children
      | `Parallel n -> group true n.loop n.children
      | `Requirement _ -> raise Invalid
      | `Delay n -> advance at n.delay
      | `Animation n -> advance at n.duration
      | `Sound _ -> at
      | effect ->
        earliest := min (seconds at) !earliest;
        (match effect with
         | `Hit n when n.strike_cue = Some `Each || (repeated && n.strike_cue = Some `RepeatsOnly) ->
           beats := seconds at :: !beats; at
         | `Move n -> advance at n.duration
         | _ -> at)
    in
    try
      ignore (check_node 1 false 0L root);
      let initial = match first with
        | Some t -> f32 t
        | None -> !earliest
      in
      let rec increasing prev = function
        | [] -> true
        | t :: rest -> t > prev && increasing t rest
      in
      Float.is_finite initial && increasing initial (List.sort Float.compare !beats)
    with Invalid -> false
  in
  match skill.attack_timing, skill.hit_delay with
  | None, None -> not (has_hit (fun n -> Option.is_some n.strike_cue) root)
  | Some (`Strike _), Some t -> Float.is_finite t && t >= 0.05 && check (Some t)
  | Some (`FirstEffectFor _), None -> check None
  | _ -> false
;;

(* A direct hit in a basic attack requires swing timing. *)
let basic_attack_missing_swing (skill : Skill_t.skill) =
  match skill.attack_timing, skill.hit_delay with
  | Some (`Strike _), Some _ -> false
  | _ -> has_hit (fun _ -> true) skill.execution_root.child
;;

(* The projectile references of the Projectile nodes of an action tree *)
let rec projectile_nodes (node : Skill_t.skill_action_node_internal) =
  match node with
  | `Projectile n -> [ n.projectile ]
  | `Sequence n -> List.concat_map projectile_nodes n.children
  | `Parallel n -> List.concat_map projectile_nodes n.children
  | `Requirement n -> projectile_nodes n.child
  | `Trap n -> projectile_nodes n.child
  | `Delay _ | `Animation _ | `Sound _ | `AttackVoice _ | `Hit _ | `Status _ | `Bubble _ | `Summon _ | `CallDrain _ | `Move _ | `Interrupt _ | `Cleanse _ | `Pull _ -> []
;;

(* The projectile references of the Projectile nodes that launch a ring of shots *)
let rec ring_projectiles (node : Skill_t.skill_action_node_internal) =
  match node with
  | `Projectile { ring = Some _; projectile; _ } -> [ projectile ]
  | `Sequence n -> List.concat_map ring_projectiles n.children
  | `Parallel n -> List.concat_map ring_projectiles n.children
  | `Requirement n -> ring_projectiles n.child
  | `Trap n -> ring_projectiles n.child
  | _ -> []
;;

(* The Projectile nodes that scatter their shots, with how far *)
let rec scattered_projectiles (node : Skill_t.skill_action_node_internal) =
  match node with
  | `Projectile { scatter = Some s; projectile; _ } -> [ projectile, s.spread ]
  | `Sequence n -> List.concat_map scattered_projectiles n.children
  | `Parallel n -> List.concat_map scattered_projectiles n.children
  | `Requirement n -> scattered_projectiles n.child
  | _ -> []
;;

(* A sound adds at most one layer for a damage kind, and a list that adds none is not written *)
let distinct_kind_sounds (layers : Audio_t.kind_sound list option) =
  Option.fold
    ~none:true
    ~some:(fun layers ->
      let kinds = List.map (fun (l : Audio_t.kind_sound) -> l.kind) layers in
      kinds <> [] && List.length (List.sort_uniq compare kinds) = List.length kinds)
    layers
;;

(* A skill's vfx element names a look that differs from its kind (one fact, one place): an element equal to the
   kind is refused *)
let vfx_element_fits ~(kind : Effect_t.damage_kind) (v : Vfx_t.skill_vfx) =
  Option.fold
    ~none:true
    ~some:(fun element ->
      (element :> [ Vfx_t.vfx_element | Effect_t.damage_kind ])
      <> (kind :> [ Vfx_t.vfx_element | Effect_t.damage_kind ]))
    v.element
;;

let charge_stages_ordered (charge : Skill_t.skill_charge) =
  let rec ordered after power = function
    | [] -> true
    | (stage : Skill_t.charge_stage) :: rest ->
      stage.after > after && stage.power > power && ordered stage.after stage.power rest
  in
  charge.stages <> [] && ordered 0. 1. charge.stages
;;

(* The seconds from the start of a cast to its first effect, as the scheduler of fey_core counts them. *)
let first_effect_secs (root : Skill_t.skill_action_requirement_node) =
  let exception Effect of float in
  (* The end of [node] started at [at]; raises at the first effect of a sequence. *)
  let rec walk at (node : Skill_t.skill_action_node_internal) =
    match node with
    | `Sequence n -> List.fold_left walk at n.children
    | `Parallel n ->
      let ends, effects =
        List.partition_map
          (fun child -> try Left (walk at child) with Effect t -> Right t)
          n.children
      in
      (match effects with
       | [] -> List.fold_left Float.max at ends
       | first :: rest -> raise (Effect (List.fold_left Float.min first rest)))
    | `Requirement n -> walk at n.child
    | `Delay n -> at +. n.delay
    | `Animation n -> at +. n.duration
    | `Sound _ -> at
    | _ -> raise (Effect at)
  in
  match walk 0. root.child with
  | _ -> None
  | exception Effect t -> Some t
;;

(* The strike is the end of the time to the first effect: some of it is left to wind up. *)
let charge_strike_fits (skill : Skill_t.skill) (charge : Skill_t.skill_charge) =
  match first_effect_secs skill.execution_root with
  | None -> false
  | Some t -> charge.strike > 0. && charge.strike < t
;;

let rec action_leaves (node : Skill_t.skill_action_node_internal) =
  match node with
  | `Sequence n -> List.concat_map action_leaves n.children
  | `Parallel n -> List.concat_map action_leaves n.children
  | `Requirement n -> action_leaves n.child
  | `Trap n -> action_leaves n.child
  | _ -> [ node ]
;;

let presentation_sources root =
  List.concat_map
    (fun (node : Skill_t.skill_action_node_internal) ->
      let marked roles = List.map (fun role -> role, node) (Option.value ~default:[] roles) in
      match node with
      | `Hit n -> marked n.presentation_roles
      | `Status n -> marked n.presentation_roles
      | `Interrupt n -> marked n.presentation_roles
      | `Projectile n -> marked n.presentation_roles
      | `Bubble n -> marked n.presentation_roles
      | _ -> [])
    (action_leaves root)
;;

(* Match fey_core::skill::aim::aimed_by_direction for a non-channel cast without a target.
   The first largest positive extent decides whether a direction can be supplied at all.
   The preview itself always comes from the marked node. *)
let cast_accepts_direction root =
  let consider ((extent, _) as best) (m : Effect_t.effect_target_mechanic_internal) =
    match m with
    | `Circle c when c.radius > extent -> c.radius, false
    | `Cone c when c.radius > extent -> c.radius, true
    | `Rectangle r when r.height > extent -> r.height, true
    | _ -> best
  in
  List.fold_left
    (fun best (node : Skill_t.skill_action_node_internal) ->
      match node with
      | `Hit n -> consider best n.hit_effect.target_mechanic
      | `Cleanse n -> consider best n.target_mechanic
      | `Interrupt n -> consider best n.target_mechanic
      | _ -> best)
    (0., false)
    (action_leaves root)
  |> snd
;;

let valid_presentation (skill : Skill_t.skill) =
  let sources = presentation_sources skill.execution_root.child in
  let roles = List.map fst sources in
  let ground = skill.target_type = `Position && Option.is_none skill.channel in
  let direction = skill.target_type = `None && Option.is_none skill.channel in
  let radial (m : Effect_t.effect_target_mechanic_internal) =
    match m with
    | `Circle c -> c.radius > 0.
    | `Cone c -> c.radius > 0. && c.angle >= 1. && c.angle <= 360.
    | _ -> false
  in
  let line (m : Effect_t.effect_target_mechanic_internal) =
    match m with
    | `Rectangle r -> r.width > 0. && r.height > 0.
    | _ -> false
  in
  let preview m =
    match m with
    | `Circle _ -> ground && radial m
    | _ -> (ground || (direction && cast_accepts_direction skill.execution_root.child)) && (radial m || line m)
  in
  let compatible (role, (node : Skill_t.skill_action_node_internal)) =
    match role, node with
    | `Preview, `Hit n -> preview n.hit_effect.target_mechanic
    | `Preview, `Status n -> preview n.status_effect.target_mechanic
    | `Preview, `Interrupt n -> preview n.target_mechanic
    | `Preview, `Bubble n -> ground && n.radius > 0.
    | `Preview, `Projectile _ -> ground || (skill.target_type = `None && Option.is_some skill.channel)
    | `ReleaseReach, `Hit n -> radial n.hit_effect.target_mechanic
    | `ReleaseReach, `Status n -> radial n.status_effect.target_mechanic
    | `FlightLine, `Hit n -> line n.hit_effect.target_mechanic
    | _ -> false
  in
  (ground || skill.clamp_cursor <> Some true)
  && List.length roles = List.length (List.sort_uniq compare roles)
  && List.for_all compatible sources
;;

(* An effect key (vfx.atd): lowercase words, digits and "-" in groups joined by "/". *)
let vfx_key (k : string) =
  let word_char c = (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '-' in
  k <> ""
  && String.split_on_char '/' k
     |> List.for_all (fun g -> g <> "" && String.for_all word_char g)
;;

let vfx_key_if_some (k : string option) =
  match k with
  | None -> true
  | Some k -> vfx_key k
;;

(* Match the client's f32 conversion and reciprocal, including subnormal durations. *)
let valid_release_scale scale =
  let f32 x = Int32.float_of_bits (Int32.bits_of_float x) in
  let duration = f32 scale in
  float_positive duration && float_positive (f32 (1. /. duration))
;;

let valid_triggered_release (v : Vfx_t.skill_vfx) =
  match v.triggered_release with
  | None -> true
  | Some r ->
      Option.fold ~none:false ~some:vfx_key v.release
      && Option.fold ~none:true ~some:valid_release_scale r.duration_scale
;;

(* What a trap does when it goes off happens at its place, wherever its owner is: nothing that needs or starts at the
   body of the caster. It may take its time (a Delay): the sim runs it to its end, also when the owner falls *)
let validate_trap_node (n : Skill_t.skill_action_trap_node) =
  let at_a_place (m : Effect_t.effect_target_mechanic_internal) =
    match m with
    | `Circle _ | `Self _ | `Team _ -> true
    | `Selected _ | `Rectangle _ | `Cone _ -> false
  in
  let rec allowed (node : Skill_t.skill_action_node_internal) =
    match node with
    | `Sequence n -> List.for_all allowed n.children
    | `Parallel n -> List.for_all allowed n.children
    | `Hit n -> n.along = None && at_a_place n.hit_effect.target_mechanic
    | `Status n -> n.along = None && at_a_place n.status_effect.target_mechanic
    | `Interrupt n -> at_a_place n.target_mechanic
    | `Cleanse n -> at_a_place n.target_mechanic
    | `Delay _ | `Sound _ | `Bubble _ -> true
    | `Animation _ | `Requirement _ | `Projectile _ | `Move _ | `Summon _ | `CallDrain _ | `Trap _ | `Pull _ | `AttackVoice _ -> false
  in
  allowed n.child
;;

let has_node wanted (skill : Skill_t.skill) =
  let rec has (node : Skill_t.skill_action_node_internal) =
    wanted node
    ||
    match node with
    | `Sequence n -> List.exists has n.children
    | `Parallel n -> List.exists has n.children
    | `Requirement n -> has n.child
    | _ -> false
  in
  has skill.execution_root.child
;;

let throws_trap = has_node (function `Trap _ -> true | _ -> false)
let puts_a_status = has_node (function `Status _ -> true | _ -> false)
let launches_a_projectile = has_node (function `Projectile _ -> true | _ -> false)
let calls_a_body = has_node (function `Summon _ -> true | _ -> false)

(* A pull is at most one, and nothing decides at the cast whether or when it comes: a client reads it from the skill *)
let pull_is_foreseen (skill : Skill_t.skill) =
  let rec pulls plain (node : Skill_t.skill_action_node_internal) =
    match node with
    | `Pull _ -> [ plain ]
    | `Sequence n -> List.concat_map (pulls (plain && n.loop = 1)) n.children
    | `Parallel n -> List.concat_map (pulls (plain && n.loop = 1 && n.pick = None)) n.children
    | `Requirement n -> pulls false n.child
    | `Trap n -> pulls false n.child
    | _ -> []
  in
  match pulls (Option.is_none skill.charge) skill.execution_root.child with
  | [] | [ true ] -> true
  | _ -> false
;;

(* A trap is thrown at a point of the ground *)
let trap_is_aimed (skill : Skill_t.skill) = (not (throws_trap skill)) || skill.target_type = `Position

(* A sound heard at the aimed place needs a skill that is aimed at one *)
let aimed_sound_has_a_place (skill : Skill_t.skill) =
  match skill.target_type with
  | `None | `Self -> not (has_node (function `Sound { at_aim = Some true; _ } -> true | _ -> false) skill)
  | _ -> true
;;

(* What shows on a body for as long as a status of the skill is on it needs a trap or a status, its own or one that
   what it launches brings (the projectile's own file says which) *)
let held_effect_has_a_hold (skill : Skill_t.skill) =
  match skill.vfx with
  | Some { held = Some _; _ } -> throws_trap skill || puts_a_status skill || launches_a_projectile skill
  | _ -> true
;;

(* What shows on a body that is called needs a skill that calls one *)
let called_effect_has_a_body (skill : Skill_t.skill) =
  match skill.vfx with
  | Some { called = Some _; _ } -> calls_a_body skill
  | _ -> true
;;

(* A skill that revives targets a dead ally and a skill that targets a dead ally revives: the target type names
   the corpse the revive hit stands up *)
let validate_skill (skill : Skill_t.skill) =
  valid_presentation skill
  && (Option.is_none skill.breaks_on_equal || Option.is_some skill.breaks_at)
  && Option.fold ~none:true ~some:valid_triggered_release skill.vfx
  && valid_attack_timing skill
  && Option.fold ~none:true ~some:charge_stages_ordered skill.charge
  && Option.fold ~none:true ~some:(charge_strike_fits skill) skill.charge
  && Option.fold ~none:true ~some:(vfx_element_fits ~kind:skill.kind) skill.vfx
  && has_revive_hit (`Requirement skill.execution_root) = (skill.target_type = `DeadAlly)
  && trap_is_aimed skill
  && aimed_sound_has_a_place skill
  && pull_is_foreseen skill
  && held_effect_has_a_hold skill
  && called_effect_has_a_body skill
  && (skill.channel = None
      || (skill.target_type = `None && skill.walk_while_casting <> Some true))
;;

(* An execute bonus: below a fraction of the health in (0, 1], a factor of at least 1 *)
let validate_execute_bonus (b : Effect_t.execute_bonus) = b.below > 0. && b.below <= 1. && b.factor >= 1.

(* The share of the Health a hit or a tick takes that heals who dealt it *)
let drain_share (share : float option) = Option.fold ~none:true ~some:(fun d -> d > 0. && d <= 5.) share

(* A revive stands up the selected dead ally: one scaler whose base is the percent (above 0, at most 100) of its
   maximum health and mana it returns with. Only a Damage hit executes, hits harder from behind (a factor in [1, 5]), knocks back, pulls, hooks, gathers or drains (a share in (0, 5]); a knockback, a
   pull, a hook or a gather is a positive distance and a hit has at most one of them; only a circle has a middle to gather to *)
let validate_hit_effect (effect : Effect_t.hit_effect) =
  let damage_only =
    effect.execute = None
    && effect.from_behind = None
    && effect.knockback = None
    && effect.pull = None
    && effect.hook = None
    && effect.gather = None
    && effect.mana_on_hit = None
    && effect.drain = None
    && effect.drain_to_summoner = None
  in
  (* A share already holds the firing hit's crit: the hit that carries it cannot crit again. *)
  let share_ok =
    Option.fold ~none:true ~some:(fun s -> s > 0. && s <= 2. && not effect.can_crit) effect.trigger_share
  in
  let no_share = effect.trigger_share = None in
  match effect.hit_type with
  | `Revive ->
    effect.school = None
    && damage_only
    && no_share
    &&
    (match effect.target_mechanic, effect.target, effect.scalers with
     | `Selected _, `Ally, [ { base; _ } ] -> base > 0. && base <= 100.
     | _ -> false)
  | `Damage ->
    let positive = Option.fold ~none:true ~some:(fun d -> d > 0.) in
    positive effect.knockback
    && positive effect.pull
    && positive effect.hook
    && positive effect.gather
    && (effect.gather = None || match effect.target_mechanic with `Circle _ -> true | _ -> false)
    && positive effect.mana_on_hit
    && drain_share effect.drain
    && (Option.is_none effect.drain_to_summoner || Option.is_some effect.drain)
    && Option.fold ~none:true ~some:(fun f -> f >= 1. && f <= 5.) effect.from_behind
    && List.length (List.filter Option.is_some [ effect.knockback; effect.pull; effect.hook; effect.gather ]) <= 1
    && share_ok
  | `Heal -> damage_only && share_ok
  | `Threat | `Mana -> effect.school = None && damage_only && no_share
;;

(* A share of the hit that fired a trigger exists only in a trigger's effects: a skill node or a projectile has no
   such hit *)
let outside_a_trigger (effect : Effect_t.hit_effect) = effect.trigger_share = None

(* What a pulse renews lasts a time of its own, one Chrono duration, and a dispel leaves nothing to renew *)
let pulsed_is_timed (effect : Effect_t.status_effect) =
  effect.pulsed <> Some true
  || (effect.dispel <> Some true
      &&
      match effect.durations with
      | [ { duration = `Chrono; value } ] -> value > 0.
      | _ -> false)
;;

(* A dispel removes a status; there is nothing to scale or time *)
let validate_status_effect (effect : Effect_t.status_effect) =
  drain_share effect.drain
  && pulsed_is_timed effect
  &&
  match effect.dispel with
  | Some true -> effect.scalers = [] && effect.durations = [] && effect.drain = None
  | Some false | None -> true
;;

(* At least one effect, each applying a status to Self without dispelling. *)
let validate_self_effects (effects : Effect_t.status_effect list) =
  effects <> []
  && List.for_all
       (fun (e : Effect_t.status_effect) ->
         e.dispel <> Some true
         &&
         match e.target_mechanic with
         | `Self _ -> true
         | _ -> false)
       effects
;;

let validate_self_effects_if_some = Option.fold ~none:true ~some:validate_self_effects

let validate_crossing_wave (w : Character_t.crossing_wave) = w.warning +. w.travel < w.every

let validate_closing_in (c : Character_t.closing_in) = c.until < c.from

(* A ring's hole is smaller than the ring *)
let validate_circle (c : Effect_t.effect_target_mechanic_circle) =
  Option.fold ~none:true ~some:(fun inner -> inner < c.radius) c.inner

(* A pack trait's below-health threshold is a fraction strictly between 0 and 1 *)
let validate_low_health_below (x : float) = Float.is_finite x && x > 0. && x < 1.

(* A pack trait does at least one thing (fey-rs #53) *)
let validate_pack_trait (t : Pack_trait_t.pack_trait) =
  Option.fold ~none:false ~some:(fun l -> l <> []) t.multipliers
  || Option.is_some t.renew
  || Option.is_some t.below_health
  || t.hunts_healers = Some true
;;

(* A curse's pack traits: a share in (0, 1] and a non-empty list of PackTrait references, none twice *)
let validate_pack_traits (p : Curse_t.pack_traits) =
  Float.is_finite p.share
  && p.share > 0.
  && p.share <= 1.
  && p.traits <> []
  && List.for_all (fun (r : entity_reference) -> r.entity_type = `PackTrait) p.traits
  && List.length (List.sort_uniq compare (List.map (fun (r : entity_reference) -> r.id) p.traits))
     = List.length p.traits
;;

(* A curse rank changes at least one knob: a rate, gold, healing or price multiplier off 1, extra adds, shells or volatile off 0, an affix whose multiplier is off 1, or pack traits *)
let curse_effect_changes (e : Curse_t.curse_effect) =
  Option.value e.rate ~default:1. <> 1.
  || Option.value e.extra_adds ~default:0. <> 0.
  || List.exists (fun (a : Quest_t.tier_affix) -> a.multiplier <> 1.) (Option.value e.affixes ~default:[])
  || Option.value e.gold_multiplier ~default:1. <> 1.
  || Option.is_some e.pack_traits
  || Option.value e.healing_multiplier ~default:1. <> 1.
  || Option.value e.price_multiplier ~default:1. <> 1.
  || Option.value e.shells ~default:0 <> 0
  || Option.value e.volatile ~default:0. <> 0.
;;

(* A curse's description fits the one line of its lobby row: at most 80 characters (fey-rs #591) *)
let curse_metadata (m : Common_t.metadata) = string_max_length 80 m.description

(* A rank with shells names the status one shell is, and a rank without shells names none (fey-rs#791) *)
let curse_shells_named (e : Curse_t.curse_effect) =
  Option.value e.shells ~default:0 > 0 = Option.is_some e.shell_status
;;

(* A rank that leaves bombs says what its bomb is, and a rank that leaves none says no bomb (fey-rs H208 of #565) *)
let curse_bomb_named (e : Curse_t.curse_effect) = Option.value e.volatile ~default:0. > 0. = Option.is_some e.bomb

(* A curse whose ranks leave bombs says how they look, and one whose ranks leave none says no look (fey-rs H232 of #565) *)
let validate_curse_bomb_look (c : Curse_t.curse) =
  List.exists (fun (e : Curse_t.curse_effect) -> Option.is_some e.bomb) c.ranks = Option.is_some c.bomb_look
;;

(* A curse has 1 to 4 ranks, each of which changes at least one knob (fey-rs #591) *)
let validate_curse_ranks (ranks : Curse_t.curse_effect list) =
  let n = List.length ranks in
  n >= 1
  && n <= 4
  && List.for_all (fun e -> curse_effect_changes e && curse_shells_named e && curse_bomb_named e) ranks
;;

(* A factor on damage dealt changes it: positive, finite and not 1 *)
let damage_factor x = Float.is_finite x && x > 0. && x <> 1.

(* A stack's per-position magnitudes name at least one stack *)
let validate_stack_magnitudes (x : float list option) =
  Option.fold ~none:true ~some:(fun l -> list_min_length 1 l && List.for_all Float.is_finite l) x
;;

(* A stack that every application renews says once how it lasts: a full one is renewed as well, and it neither piles up
   without a cap (that one is renewed anyway) nor fades *)
let validate_status_stack (stack : Status_t.status_stack) =
  Option.is_none stack.renews
  || (stack.accumulate <> Some true
      && stack.decay <> Some true
      && (match stack.full_stack with
          | None | Some `RefreshAll -> true
          | Some (`ReplaceOldest | `ReplaceWeakest) -> false))
;;

(* A burst threshold is a fraction of the source's maximum health, in (0, 1] *)
let validate_break_burst (x : float option) =
  Option.fold ~none:true ~some:(fun f -> Float.is_finite f && f > 0. && f <= 1.) x
;;

(* A status kept through death is a pure stat change (status.atd) *)
let validate_keeps_through_death (s : Status_t.status) =
  s.keeps_through_death <> Some true
  ||
  match s.mechanic with
  | `StatChange _ -> true
  | _ -> false
;;

let without_card_combos (triggers : Trigger_t.trigger list option) =
  List.for_all
    (fun (t : Trigger_t.trigger) ->
      List.for_all (fun (e : Trigger_t.trigger_effect) -> e.card_combo <> Some true) t.effects)
    (Option.value ~default:[] triggers)
;;

(* A status: kept through death only as a stat change; a hit over time names the kind of its ticks, and a status
   with an effect the kind that colours it *)
let validate_status (s : Status_t.status) =
  validate_keeps_through_death s
  && (Option.is_none s.escape_alone || Option.is_some s.break_burst)
  && (match s.mechanic with
      | `ElementPower _ -> s.stack.full_stack = Some `ReplaceOldest && s.stack.accumulate <> Some true
      | `Charge { spend_on = `Full; _ } -> Option.value ~default:[] s.triggers <> [] && s.stack.accumulate <> Some true
      | `Charge _ -> Option.value ~default:[] s.triggers = []
      | _ -> true)
  && (match s.target_health_share, s.mechanic with
      | None, _ -> true
      | Some n, (`Shield _ | `HitOverTime { hit = `Heal; _ }) -> n > 0. && n <= 1.
      | _ -> false)
  && (match s.passive_strength, s.mechanic, s.duration with
      | None, _, _ -> true
      | Some _, `HitOverTime { hit = `Damage; tick_rate = 1.; _ }, Some _ -> true
      | _ -> false)
  && without_card_combos s.triggers
  && (s.fixed_strength <> Some true
      ||
      match s.mechanic with
      | `StatChange _ | `Shield _ | `HitOverTime _ -> true
      | `ElementPower _ | `Charge _ | `DoubleHit _ | `Invulnerable _ | `ReadyCrit _ | `Control _ | `CrowdControl _
      | `Submerge _ | `HitShield _ | `Swallow _ | `Open _ | `Dormant _ | `DamageDealt _ -> false)
  && (match s.mechanic with
      | `Control { swap_guard = Some _; mode; _ } -> mode = `SwapWithSource
      | _ -> true)
  && (match s.mechanic with
      | `Control { mode = `Dominate | `SwapWithSource; windup_secs; _ } ->
        Option.fold ~none:false ~some:float_positive windup_secs
      | `Control { mode = `Shuffle; windup_secs; _ } -> Option.is_none windup_secs
      | _ -> true)
  && (Option.is_some s.kind
      ||
      match s.mechanic, s.vfx with
      | (`HitOverTime _ | `Swallow _), _ | _, Some _ -> false
      | _, None -> true)
;;

(* Per-level growth of a skill's power: never negative (a level never weakens) *)
let validate_growth (x : float option) = Option.fold ~none:true ~some:(float_min 0.) x
let validate_cooldown_per_level (x : float option) =
  Option.fold ~none:true ~some:(float_between 0. 0.1) x
;;

(* A health share: above 0, at most 1 *)
let share_below_one_if_some = Option.fold ~none:true ~some:float_share_below_one
let share_if_some (x : float option) = Option.fold ~none:true ~some:(fun x -> x > 0. && x <= 1.) x

let validate_max_level (x : int option) = Option.fold ~none:true ~some:(int_min 1) x

(* A monster's own damage or Health growth, a factor on the global growth: 0 (flat) to 3 *)
let validate_monster_growth (x : float option) = Option.fold ~none:true ~some:(float_between 0. 3.) x

(* A trigger effect does exactly one thing *)
let shared_heal (e : Trigger_t.trigger_effect) =
  match e.heal_share with
  | None -> true
  | Some share ->
    share > 0. && share <= 1. && e.stacks = None && e.per_stack = None
    && (match e.hit, e.status with
        | Some h, None -> h.hit_type = `Heal && h.scalers = [] && h.trigger_share = None && not h.can_crit
        | None, Some s -> s.dispel <> Some true && s.scalers = [] && s.durations = [] && s.pulsed <> Some true
        | _ -> false)
;;

let validate_trigger_effect (effect : Trigger_t.trigger_effect) =
  List.length
    (List.filter
       Fun.id
       [ Option.is_some effect.hit
       ; Option.is_some effect.status
       ; Option.is_some effect.skill
       ; Option.is_some effect.summon
       ; Option.is_some effect.repeat_trap
       ; Option.is_some effect.echo
       ; Option.is_some effect.spread
       ; Option.is_some effect.imbue
       ; Option.is_some effect.collapse
       ; Option.is_some effect.shorten_cooldowns
       ; Option.is_some effect.gold
       ])
  = 1
  && Option.fold ~none:true
       ~some:(fun (c : Trigger_t.trigger_collapse) -> Option.fold ~none:true ~some:float_positive c.factor)
       effect.collapse
  && shared_heal effect
  && Option.fold ~none:true ~some:float_positive effect.shorten_cooldowns
  && Option.fold ~none:true ~some:float_positive effect.repeat_trap
  && Option.fold ~none:true ~some:(int_min 1) effect.gold
  && (match effect.stacks, effect.status with
      | None, _ -> true
      | Some n, Some s -> n >= 1 && s.dispel <> Some true
      | _ -> false)
  && (Option.is_none effect.most_hurt || Option.is_some effect.hit)
  && (Option.is_none effect.per_stack || Option.is_some effect.hit)
  && (Option.is_none effect.whole || Option.is_some effect.skill)
  && (effect.imbued <> Some true
      || Option.fold ~none:false ~some:(fun (h : Effect_t.hit_effect) -> Option.is_none h.kind) effect.hit)
;;

(* A trigger's summon lives for a while, has some Health, and at least one may stand *)
let validate_trigger_summon (summon : Trigger_t.trigger_summon) =
  float_positive summon.lifetime
  && summon_shares_ok ~health:summon.health_share ~damage:summon.damage_share
  && int_min 1 summon.max_alive
  && Option.fold ~none:true ~some:float_positive summon.seek
;;

let validate_trigger_echo (echo : Trigger_t.trigger_echo) =
  float_min 0. echo.delay && float_positive echo.share
;;

(* A stack that ticks for nothing carries no wound *)
let validate_trigger_spread (spread : Trigger_t.trigger_spread) = spread.scalers <> []

let validate_trigger_imbue (imbue : Trigger_t.trigger_imbue) =
  let ids = List.map (fun (r : Common_t.entity_reference) -> r.id) imbue.marks in
  imbue.marks <> []
  && List.length ids = List.length (List.sort_uniq compare ids)
;;

(* A patch on the ground: a positive stride, a delay that is one, pulses that repeat only with both their interval and
   how long they go on, and effects that reach each enemy standing in it. No hit fired it, so none takes a share. *)
let validate_ground_pulse (effects : Trigger_t.trigger_effect list) =
  let at_the_enemy (m : Effect_t.effect_target_mechanic_internal) (target : Effect_t.effect_target) =
    match m with
    | `Selected _ -> target = `Enemy
    | _ -> false
  in
  let pulse (e : Trigger_t.trigger_effect) =
    e.card_combo = None
    && e.exclude_other = None
    && e.summon = None
    && e.repeat_trap = None
    && e.echo = None
    && e.spread = None
    && e.imbue = None
    && e.imbued = None
    && e.collapse = None
    && e.per_stack = None
    && e.gold = None
    && e.shorten_cooldowns = None
    && e.heal_share = None
    && e.most_hurt = None
    && e.stacks = None
    &&
    match e.hit, e.status, e.skill with
    | Some h, None, None -> outside_a_trigger h && at_the_enemy h.target_mechanic h.target
    | None, Some s, None -> at_the_enemy s.target_mechanic s.target
    | _ -> false
  in
  effects <> [] && List.for_all pulse effects
;;

let validate_patch (patch : Status_t.patch) =
  let positive_if_some = Option.fold ~none:true ~some:float_positive in
  (* The last pulse comes at [seconds]: a whole number of intervals, each a whole number of ticks (30 a second) *)
  let whole x = Float.abs (x -. Float.round x) < 1e-6 in
  (match patch.when_ with
   | `Steps metres -> float_positive metres
   | `Death -> true)
  && positive_if_some patch.delay
  && (match patch.every, patch.seconds with
      | None, None -> true
      | Some every, Some seconds ->
        float_min 0.1 every && Float.is_finite seconds && seconds >= every && whole (every *. 30.) && whole (seconds /. every)
      | _ -> false)
  && if patch.shelter = Some true
     then patch.effects = [] && Option.is_some patch.delay && patch.every = patch.seconds && Option.is_some patch.seconds
     else validate_ground_pulse patch.effects
;;

let trigger_key_regex = Re.Perl.compile_pat "^[a-zA-Z0-9_-]{3,64}$"

(* A Death trigger has no selected target (its effects centre on the corpse): none of its hit or status
   effects may aim at Selected, which would hit nobody. A skill effect's mechanics sit in the skill, out of
   sight here. *)
let death_aims_at_no_selected (trigger : Trigger_t.trigger) =
  let selected (m : Effect_t.effect_target_mechanic_internal) =
    match m with
    | `Selected _ -> true
    | _ -> false
  in
  trigger.on <> `Death
  || List.for_all
       (fun (e : Trigger_t.trigger_effect) ->
         not
           (Option.fold ~none:false ~some:(fun (h : Effect_t.hit_effect) -> selected h.target_mechanic) e.hit
            || Option.fold ~none:false ~some:(fun (s : Effect_t.status_effect) -> selected s.target_mechanic) e.status))
       trigger.effects
;;

(* Repeats above 0 on a terminal trigger is a dead combination: its effects raise no further triggers, so it can
   never fire again in the chain it fired in (repeats 0 stays allowed: once over the whole chain) *)
let repeats_need_a_running_chain (trigger : Trigger_t.trigger) =
  not (Option.value ~default:0 trigger.repeats > 0 && trigger.terminal = Some true)
;;

(* An echo repeats the cast that raised the trigger, so only a finished cast has one; terminal: an echo starts no other *)
let echo_answers_a_finished_cast (trigger : Trigger_t.trigger) =
  List.for_all (fun (e : Trigger_t.trigger_effect) -> Option.is_none e.echo) trigger.effects
  || (List.mem trigger.on [ `CastFinish; `SummonerCastFinish ] && trigger.terminal = Some true)
;;

(* Only a hit has others struck by the same blow, and only a finished cast has an element to leave *)
let spread_and_imbue_have_their_event (trigger : Trigger_t.trigger) =
  List.for_all
    (fun (e : Trigger_t.trigger_effect) ->
      (Option.is_none e.spread || trigger.on = `Hit) && (Option.is_none e.imbue || trigger.on = `CastFinish))
    trigger.effects
;;

let trap_effects (t : Trigger_t.trigger) =
  let sprung = t.on = `TrapSprung in
  List.for_all
    (fun (e : Trigger_t.trigger_effect) ->
      (Option.is_none e.repeat_trap || sprung)
      && (t.centre <> Some `Caught
          || (e.exclude_other = None
              && match t.on, e.hit, e.status with
                 | `TrapSprung, Some { target_mechanic = `Selected _; target = `Enemy; hit_type = `Damage; _ }, _ -> true
                 | (`Hit | `Crit), _, Some { target_mechanic = `Selected _; target = `Enemy; _ } -> t.once_per_blow = Some true
                 | _ -> false)))
    t.effects
;;

(* A collapse ends stacks on somebody the owner just struck or afflicted *)
let collapse_answers_a_blow (trigger : Trigger_t.trigger) =
  List.for_all (fun (e : Trigger_t.trigger_effect) -> Option.is_none e.collapse) trigger.effects
  || List.mem trigger.on [ `Hit; `Crit; `StatusApplied ]
;;

(* A hit for each stack counts them on somebody who lives: the dead have none *)
let per_stack_counts_the_living (trigger : Trigger_t.trigger) =
  List.for_all (fun (e : Trigger_t.trigger_effect) -> Option.is_none e.per_stack) trigger.effects
  || not (List.mem trigger.on [ `Kill; `AllyDeath; `EnemyDeath ])
;;

(* The status filter: on StatusApplied the one that was applied, on a blow (Hit, Crit) one the struck one already
   carried, at least [min_stacks] of it (one when absent) *)
let status_filter_has_its_event (trigger : Trigger_t.trigger) =
  match trigger.status, trigger.min_stacks with
  | None, None -> true
  | None, Some _ -> false
  | Some _, least -> Option.fold ~none:true ~some:(int_min 1) least && List.mem trigger.on [ `StatusApplied; `Hit; `Crit ]
;;

(* What a status inflicts is asked of the one that was applied: at least one thing, each once *)
let inflicts_ask_of_a_status (trigger : Trigger_t.trigger) =
  match trigger.inflicts with
  | None -> true
  | Some asked ->
    trigger.on = `StatusApplied && asked <> [] && List.length asked = List.length (List.sort_uniq compare asked)
;;

(* Probability and cooldown in range, a key, at least one effect, max_chain and repeats at least 0, no repeats above 0
   on a terminal trigger; the status filter only makes sense for StatusApplied, Hit and Crit, and min_stacks only with a
   status filter; first_attack only on Hit; skip_ticks only on the events a tick raises, skip_bosses on a Hit and the
   death of another, skip_summons also on AllyBelow and hurt_by_owner only on EnemyDeath; a Death trigger aims at no Selected; an echo
   answers a finished cast, and so does an imbue; a spread answers a hit, and a collapse a blow; a hit for each stack
   never answers a death *)
let validate_trigger (trigger : Trigger_t.trigger) =
  Re.execp trigger_key_regex trigger.key
  && (match trigger.on, trigger.below_share with
      | `AllyBelow, Some n -> n > 0. && n <= 1.
      | `AllyBelow, None | _, Some _ -> false
      | _, None -> true)
  && (trigger.in_turn <> Some true || List.length trigger.effects >= 2)
  && (trigger.random_summon <> Some true ||
      (trigger.in_turn <> Some true &&
       match trigger.effects with
       | { summon = Some first; _ } :: (_ :: _ as rest) ->
         List.for_all (fun (e : Trigger_t.trigger_effect) ->
           match e.summon with Some s -> s.max_alive = first.max_alive | None -> false) rest
       | _ -> false))
  && float_between 0. 1. trigger.chance
  && float_min 0. trigger.cooldown
  && Option.fold ~none:true ~some:(float_min 0.) trigger.min_amount
  && Option.fold ~none:true ~some:(fun s -> s > 0. && s <= 1.) trigger.min_amount_share
  && (Option.is_none trigger.kind || List.mem trigger.on [ `Hit; `Crit; `Kill; `DamageTaken ])
  && Option.fold ~none:true ~some:(int_min 0) trigger.max_chain
  && (Option.is_none trigger.skip_ticks || List.mem trigger.on [ `Hit; `DamageTaken; `Heal ])
  && Option.fold ~none:true ~some:(int_min 0) trigger.repeats
  && Option.fold ~none:true ~some:(float_min 0.) trigger.max_range
  && trigger.effects <> []
  && status_filter_has_its_event trigger
  && inflicts_ask_of_a_status trigger
  && trap_effects trigger
  && Option.fold ~none:true ~some:(fun n -> n >= 1 && List.mem trigger.on [ `Hit; `Crit ]) trigger.min_enemies
  && (trigger.per_charge <> Some true
      || (trigger.on = `Hit && trigger.own_basic_attack = Some true && trigger.once_per_blow = Some true
          && List.for_all (fun (e : Trigger_t.trigger_effect) ->
               e.exclude_other = Some true
               && match e.hit with
                  | Some { target_mechanic = `Circle _; target = `Enemy; hit_type = `Damage; _ } -> true
                  | _ -> false) trigger.effects))
  && (Option.is_none trigger.once_per_blow || List.mem trigger.on [ `Hit; `Crit; `StatusApplied ])
  && (Option.is_none trigger.first_attack || trigger.on = `Hit)
  && (Option.is_none trigger.own_basic_attack || List.mem trigger.on [ `Hit; `Crit; `Kill ])
  && collapse_answers_a_blow trigger
  && (List.for_all (fun (e : Trigger_t.trigger_effect) -> e.heal_share = None) trigger.effects
      || (List.mem trigger.on [ `Heal; `Crit ] && trigger.terminal = Some true))
  && per_stack_counts_the_living trigger
  && Option.fold ~none:true ~some:(int_min 2) trigger.every
  && (Option.is_none trigger.skip_bosses || List.mem trigger.on [ `Hit; `Kill; `EnemyDeath ])
  && (Option.is_none trigger.skip_summons || List.mem trigger.on [ `Kill; `EnemyDeath; `AllyBelow ])
  && (Option.is_none trigger.hurt_by_owner || trigger.on = `EnemyDeath)
  && death_aims_at_no_selected trigger
  && echo_answers_a_finished_cast trigger
  && spread_and_imbue_have_their_event trigger
  && repeats_need_a_running_chain trigger
;;

(* A clamp keeps min <= max when both bounds are given *)
let validate_stat_clamp ({ min; max } : Stat_t.stat_clamp) =
  match min, max with
  | Some min, Some max -> min <= max
  | _ -> true
;;

(* The most decimals a stat shows *)
let stat_decimals = int_between 0 4

(* A display scale is a positive number *)
let stat_scale (x : float option) = Option.fold ~none:true ~some:(fun x -> x > 0.) x

(* Only the four attributes convert into other stats *)
let stat_attribute (stat : Stat_t.stat_type) =
  match stat with
  | `Vit | `Str | `Int | `Dex -> true
  | _ -> false
;;

(* The keys of the triggers of one owner are unique, and one with an imbued hit has the imbue that gives it its kind *)
let validate_triggers (triggers : Trigger_t.trigger list option) =
  match triggers with
  | None -> true
  | Some triggers ->
    let keys = List.map (fun (t : Trigger_t.trigger) -> t.key) triggers in
    let any what = List.exists (fun (t : Trigger_t.trigger) -> List.exists what t.effects) triggers in
    List.length keys = List.length (List.sort_uniq compare keys)
    && ((not (any (fun e -> e.imbued = Some true))) || any (fun e -> Option.is_some e.imbue))
;;

(* A trigger's card sentence: present and not blank *)
let has_text (t : Trigger_t.trigger) = Option.fold ~none:false ~some:(fun s -> String.trim s <> "") t.text

(* Only a status has an applier *)
let without_applier (triggers : Trigger_t.trigger list option) =
  List.for_all (fun (t : Trigger_t.trigger) -> Option.is_none t.by_applier) (Option.value ~default:[] triggers)
;;

(* The triggers of an item (weapon, equipment): unique keys, and each one has its card sentence *)
let validate_item_triggers (triggers : Trigger_t.trigger list option) =
  validate_triggers triggers
  && without_applier triggers
  && without_card_combos triggers
  && List.for_all has_text (Option.value ~default:[] triggers)
;;

(* The triggers of a status: unique keys, and none has a card sentence (they have no card line of their own) *)
let validate_status_triggers (triggers : Trigger_t.trigger list option) =
  validate_triggers triggers
  && List.for_all (fun (t : Trigger_t.trigger) -> Option.is_none t.text) (Option.value ~default:[] triggers)
;;

(* The triggers of a skill, a prefix family or a passive: as a status', but none has an applier *)
let validate_textless_triggers (triggers : Trigger_t.trigger list option) =
  validate_status_triggers triggers && without_applier triggers
;;

(* Each passive has a key of its own, a title, a sentence and at least one trigger *)
let validate_passives (passives : Balance_t.passive list) =
  let keys = List.map (fun (p : Balance_t.passive) -> p.key) passives in
  List.length keys = List.length (List.sort_uniq compare keys)
  && List.for_all
       (fun (p : Balance_t.passive) ->
         Re.execp trigger_key_regex p.key
         && String.trim p.title <> ""
         && String.trim p.text <> ""
         && p.triggers <> []
         && validate_textless_triggers (Some p.triggers)
         && without_card_combos (Some p.triggers))
       passives
;;

let validate_prefix (rules : Balance_t.prefix_rules) =
  let kinds = List.map (fun (f : Balance_t.prefix_family) -> f.kind) rules.families in
  let expected = [ `Physical; `Fire; `Frost; `Arcane; `Poison; `Holy; `Nature; `Void ] in
  let rec rising previous = function
    | [] -> true
    | (step : Balance_t.synergy_step) :: rest ->
      step.pieces > previous && step.bonus >= 0. && rising step.pieces rest
  in
  let c = rules.chance in
  rules.synergy.per_piece >= 0.
  && rising 1 rules.synergy.steps
  && List.sort compare kinds = List.sort compare expected
  && List.for_all (fun x -> x >= 0. && x <= 1.) [ c.common; c.uncommon; c.rare; c.epic; c.legendary ]
  && List.for_all
       (fun (f : Balance_t.prefix_family) ->
         let triggers = f.weapon_triggers @ f.step_triggers in
         validate_textless_triggers (Some triggers) && without_card_combos (Some triggers)
         && String.trim f.weapon_text <> ""
         && String.trim f.armour_text <> ""
         && List.for_all (fun (t : Trigger_t.trigger) -> t.on = `Hit || t.on = `Crit) triggers)
       rules.families
;;

(* A rota: one phase at least; the first has no threshold, each later one a smaller share than the one before *)
let validate_rota = function
  | None -> true
  | Some ([] : Character_t.rota_phase list) -> false
  | Some (first :: later) ->
    let rec falling previous = function
      | [] -> true
      | (p : Character_t.rota_phase) :: rest ->
        (match p.below with
         | Some share -> share < previous && falling share rest
         | None -> false)
    in
    Option.is_none first.below && falling 1. later
;;

(* The body flags of a character: ambient life is Folk or Neutral and no structure or nest; an animal (skittish)
   is Folk and no structure, nest or lurker, and has no skills of its own (its brain never casts); a hit-and-run
   fighter is no structure, nest, lurker or animal; what is cast at casters is a skill of a rooted character; what divides
   has a rota, and each part takes skills the character has *)
let validate_character_body (c : Character_t.character) =
  let flag = Option.value ~default:false in
  let side_ok faction = Option.fold ~none:true ~some:faction c.faction in
  let plain = (not (flag c.structure)) && Option.is_none c.nest in
  let ambient_ok =
    (not (flag c.ambient))
    || (plain && side_ok (function `Folk | `Neutral -> true | _ -> false))
  in
  let skittish_ok =
    Option.is_none c.skittish
    || (plain
        && (not (flag c.lurks))
        && c.skills = []
        && Option.fold ~none:false ~some:(function `Folk -> true | _ -> false) c.faction)
  in
  let hit_and_run_ok =
    (not (flag c.hit_and_run)) || (plain && (not (flag c.lurks)) && Option.is_none c.skittish)
  in
  let rooted_ok =
    (not (flag c.rooted))
    || (plain && Option.is_none c.skittish && (not (flag c.hit_and_run)) && not (flag c.ambient))
  in
  let own_room_ok = (not (flag c.own_room_only)) || flag c.rooted in
  let at_casters_ok =
    Option.fold
      ~none:true
      ~some:(fun (skill : Common_t.entity_reference) ->
        flag c.rooted && List.exists (fun (own : Common_t.entity_reference) -> own.id = skill.id) c.skills)
      c.at_casters
  in
  let rota_ok = Option.is_none c.rota || (plain && Option.is_none c.skittish) in
  let hunt_ok =
    match c.lamp_hunt with
    | None -> true
    | Some h ->
      plain && Option.is_none c.rota && h.center.id <> h.posts.id
      && h.wave.gap < h.radius *. 2.
      && List.for_all (fun skill -> List.mem skill c.skills) [ h.dive; h.breach; h.swallow; h.beam; h.hold ]
  in
  let division_ok =
    match c.division with
    | None -> true
    | Some { parts; _ } ->
      Option.is_some c.rota
      && List.for_all
           (fun (p : Character_t.division_part) -> List.for_all (fun skill -> List.mem skill c.skills) p.skills)
           parts
  in
  let rig_ok = c.body_rig <> Some `Hero || Option.is_none c.model_family in
  rooted_ok && own_room_ok && at_casters_ok && rota_ok && hunt_ok && division_ok && rig_ok && ambient_ok && skittish_ok && hit_and_run_ok
;;

(* An order to assault replaces the "go for the adventurers" flag: both together say two things *)
let validate_spawn (s : Spawn_t.spawn) = not (s.target_adventurer_on_spawn && Option.is_some s.assault)
;;

let common_regex = Re.Perl.compile_pat "^[a-zA-Z0-9_]{3,64}$"

let create_id_from ~owner ~entity_type ~key ~version =
  String.concat ":" [ owner; entity_type; key; string_of_int version ]
;;

let validate_entity_definition ~owner ~entity_type ~key ~version ~id =
  Re.execp common_regex owner
  && Re.execp common_regex key
  && int_min 1 version
  && create_id_from
       ~owner
       ~entity_type:(Entity_util.string_of_entity_type entity_type)
       ~key
       ~version
     = id
;;

let validate_entity_reference { entity_type; key; version; owner; id } =
  Re.execp common_regex owner
  && Re.execp common_regex key
  && int_min 1 version
  && create_id_from
       ~owner
       ~entity_type:(Entity_util.string_of_entity_type entity_type)
       ~key
       ~version
     = id
;;

(* The rarity a chest promises its pieces: Uncommon, Rare or Epic (a Common one is the quest card's, a Legendary one a boss's) *)
let quality_uncommon_to_epic (q : Quality_t.quality_type) =
  match q with
  | `Uncommon | `Rare | `Epic -> true
  | `None | `Common | `Legendary -> false
;;

let entity_reference_of_type (expected : Common_t.entity_type) { entity_type; _ } =
  entity_type = expected
;;

let entity_reference_of_type_if_some
  (expected : Common_t.entity_type)
  (entity_reference : entity_reference option)
  =
  match entity_reference with
  | None -> true
  | Some entity_reference -> entity_reference_of_type expected entity_reference
;;

let entity_reference_list_of_type
  min_length
  (expected : Common_t.entity_type)
  (entity_references : entity_reference list)
  =
  list_min_length min_length entity_references
  && List.for_all (entity_reference_of_type expected) entity_references
;;

(* What a quest offers a hero to pick from: one to three different pieces of gear *)
let validate_offered_items (items : entity_reference list) =
  let ids = List.map (fun (r : entity_reference) -> r.id) items in
  items <> []
  && List.length items <= 3
  && List.length (List.sort_uniq String.compare ids) = List.length ids
  && List.for_all
       (fun (r : entity_reference) -> r.entity_type = `Equipment || r.entity_type = `Weapon)
       items
;;

let entity_reference_list_of_type_if_some
  (expected : Common_t.entity_type)
  (entity_references : entity_reference list option)
  =
  match entity_references with
  | None -> true
  | Some l -> List.for_all (entity_reference_of_type expected) l
;;

let validate_entity_definition_internal
  (entity_definition : Entity_t.entity_definition_internal)
  =
  match entity_definition with
  | `Weapon { owner; id; entity_type; key; version; _ }
  | `Skill { owner; id; entity_type; key; version; _ }
  | `Equipment { owner; id; entity_type; key; version; _ }
  | `Status { owner; id; entity_type; key; version; _ }
  | `Model { owner; id; entity_type; key; version; _ }
  | `AudioClip { owner; id; entity_type; key; version; _ }
  | `Sound { owner; id; entity_type; key; version; _ }
  | `Image { owner; id; entity_type; key; version; _ }
  | `DropTable { owner; id; entity_type; key; version; _ }
  | `Character { owner; id; entity_type; key; version; _ }
  | `Projectile { owner; id; entity_type; key; version; _ }
  | `Quest { owner; id; entity_type; key; version; _ }
  | `Anchor { owner; id; entity_type; key; version; _ }
  | `Stage { owner; id; entity_type; key; version; _ }
  | `SkillBook { owner; id; entity_type; key; version; _ }
  | `WeaponClass { owner; id; entity_type; key; version; _ }
  | `RoomPrefab { owner; id; entity_type; key; version; _ }
  | `Achievement { owner; id; entity_type; key; version; _ }
  | `Balance { owner; id; entity_type; key; version; _ }
  | `PersonalQuest { owner; id; entity_type; key; version; _ }
  | `PackTrait { owner; id; entity_type; key; version; _ }
  | `Curse { owner; id; entity_type; key; version; _ } ->
    validate_entity_definition ~owner ~entity_type ~key ~version ~id
  | `QuestDifficulty { owner; id; entity_type; key; version; entity } ->
    validate_entity_definition ~owner ~entity_type ~key ~version ~id
    && key = Entity_util.string_of_quest_difficulty_type entity.difficulty_type
  | `Stat { owner; id; entity_type; key; version; entity } ->
    validate_entity_definition ~owner ~entity_type ~key ~version ~id
    && key = Entity_util.string_of_stat_type entity.stat_type
  | `Quality { owner; id; entity_type; key; version; entity } ->
    validate_entity_definition ~owner ~entity_type ~key ~version ~id
    && key = Entity_util.string_of_quality_type entity.quality_type
;;

let drop_of_type (expected : Drop_t.drop_type) (drop : Drop_t.drop_internal) =
  match (drop, expected) with
  | `Equipment _, `Equipment -> true
  | `Weapon _, `Weapon -> true
  | `SkillBook _, `SkillBook -> true
  | _ -> false
;;

let drop_list_of_type
  min_length
  (expected : Drop_t.drop_type)
  (drops : Drop_t.drop_internal list)
  =
  list_min_length min_length drops && List.for_all (drop_of_type expected) drops
;;

(* A personal quest reward (personal_quest.atd): a WeaponCache names a pool of at least 3 weapons (the cache offers
   three) and no gold, Gold names gold above 0 and no weapons, ArmourCache and SkillBook name neither *)
let validate_personal_reward (r : Personal_quest_t.personal_reward) =
  let has_weapons = Option.fold ~none:false ~some:(list_min_length 3) r.weapons in
  match r.kind with
  | `WeaponCache -> has_weapons && r.gold = None && r.min_quality = None
  | `Gold -> r.gold <> None && r.weapons = None && r.min_quality = None
  | `ArmourCache -> r.gold = None && r.weapons = None
  | `SkillBook -> r.gold = None && r.weapons = None && r.min_quality = None
;;

(* A quest (personal_quest.atd) pays at most one kind of cache: the cache item is named by the quest's id. A sworn
   quest has only ArmourCache rewards with a [min_quality]: its reward is sure *)
let validate_personal_quest (q : Personal_quest_t.personal_quest) =
  let pays kind = List.exists (fun (r : Personal_quest_t.personal_reward) -> r.kind = kind) q.rewards in
  (not (pays `WeaponCache && pays `ArmourCache))
  && (q.oath = None
      || List.for_all
           (fun (r : Personal_quest_t.personal_reward) ->
             r.kind = `ArmourCache && r.min_quality <> None)
           q.rewards)
;;

let float_min_if_some min (x : float option) =
  match x with
  | None -> true
  | Some x -> Float.is_finite x && float_min min x
;;

let float_between_if_some min max (x : float option) =
  match x with
  | None -> true
  | Some x -> Float.is_finite x && float_between min max x
;;

(* A maze's traps: a row a kind, and a cycle for the spikes, which come up by themselves, and for them alone *)
let validate_maze_traps (traps : Generator_t.maze_trap list option) =
  let sound (traps : Generator_t.maze_trap list) =
    let kinds = List.map (fun (t : Generator_t.maze_trap) -> t.kind) traps in
    traps <> []
    && List.length (List.sort_uniq compare kinds) = List.length kinds
    && List.for_all (fun (t : Generator_t.maze_trap) -> (t.kind = `Spikes) = Option.is_some t.cycle) traps
  in
  Option.fold ~none:true ~some:sound traps
;;

let int_min_if_some min (x : int option) =
  match x with
  | None -> true
  | Some x -> int_min min x
;;

(* A drop gate asks for something: a level from 1 and a rank of
   Strong or above (Normal is the default and would be a no-op); the lower-rank weight needs a rank to be
   below and is at least 1 *)
let validate_drop_gate (gate : Drop_t.drop_gate) =
  (match gate.min_level with
   | None -> true
   | Some l -> int_min 1 l)
  && (match gate.min_rank with
      | None | Some `Strong | Some `Boss -> true
      | Some `Normal -> false)
  &&
  match gate.lower_rank_weight with
  | None -> true
  | Some w -> int_min 1 w && Option.is_some gate.min_rank
;;

(* The rarity curve needs at least one tier to roll *)
let validate_rarity_weights (w : Drop_t.rarity_weights) =
  w.common + w.uncommon + w.rare + w.epic + w.legendary > 0
;;

(* The two answers of a sacrifice that are not "nothing" are shares of one draw (#541) *)
let validate_sacrifice_shrine (s : Balance_t.sacrifice_shrine) = s.reward_chance +. s.delirium_chance <= 1.0

(* The merchant rolls the kind of each piece: at least one kind needs a weight *)
let validate_merchant_kind_weights (w : Anchor_t.merchant_kind_weights) = w.equipment + w.weapon > 0

(* A guarantee is about items *)
let validate_guarantee_kind (kind : Drop_t.drop_type) =
  match kind with
  | `Equipment | `Weapon | `SkillBook -> true
;;

(* A per-player guarantee hands out a piece of equipment or a weapon, never a book *)
let validate_guarantee (g : Drop_t.drop_guarantee) =
  match g.per_player, g.kind with
  | Some true, (`Equipment | `Weapon) | (None | Some false), _ -> true
  | Some true, `SkillBook -> false
;;

(* Quality None marks a bare item: it is never a rarity to demand *)
let validate_guarantee_quality (quality : Quality_t.quality_type) =
  match quality with
  | `None -> false
  | `Common | `Uncommon | `Rare | `Epic | `Legendary -> true
;;

(* A circle needs a radius; a box needs both half extents. Coordinates must be finite. *)
let validate_obstacle (o : Stage_t.obstacle) =
  let pos = function Some x -> Float.is_finite x && x > 0. | None -> false in
  Float.is_finite o.x && Float.is_finite o.z
  && Option.fold ~none:true ~some:Float.is_finite o.yaw
  &&
  match o.shape with
  | `Circle -> pos o.radius
  | `Box -> pos o.half_x && pos o.half_z

let validate_obstacles (obstacles : Stage_t.obstacle list option) =
  Option.fold ~none:true ~some:(List.for_all validate_obstacle) obstacles

(* A gate is a valid obstacle with a unique id. *)
let validate_gate (g : Stage_t.gate) =
  validate_obstacle g.obstacle

let validate_gates (gates : Stage_t.gate list option) =
  match gates with
  | None -> true
  | Some gates ->
    let ids = List.map (fun (g : Stage_t.gate) -> g.id) gates in
    List.for_all validate_gate gates
    && List.length (List.sort_uniq String.compare ids) = List.length ids

(* Same shape rule as an obstacle: a circle needs a radius, a box both half extents *)
let validate_ground_zone (z : Stage_t.ground_zone) =
  let pos = function Some x -> Float.is_finite x && x > 0. | None -> false in
  Float.is_finite z.x && Float.is_finite z.z
  && Option.fold ~none:true ~some:Float.is_finite z.yaw
  &&
  match z.shape with
  | `Circle -> pos z.radius
  | `Box -> pos z.half_x && pos z.half_z

let validate_ground_zones (zones : Stage_t.ground_zone list option) =
  let zones = Option.value ~default:[] zones in
  let spans = List.filter_map (fun (z : Stage_t.ground_zone) -> z.span) zones in
  let unique pred = List.length (List.filter pred spans) = 1 in
  List.for_all (fun (z : Stage_t.ground_zone) ->
    validate_ground_zone z &&
    match z.span with
    | None -> true
    | Some (`River group) ->
      group <> "" && z.kind = `Water && unique ((=) (`River group))
    | Some (`Deck d) ->
      z.kind = `Paved && z.shape = `Box && d.deck_id <> ""
      && unique ((=) (`River d.group)) && unique ((=) (`Deck d))
    | Some (`Bay b) -> (b.positive || b.negative) &&
      z.kind = `Paved && z.shape = `Box &&
      List.exists (fun (other : Stage_t.ground_zone) ->
        match other.span with
        | Some (`Deck d) -> d.group = b.group && d.deck_id = b.deck_id &&
          Float.equal (Option.value other.yaw ~default:0.) (Option.value z.yaw ~default:0.)
        | _ -> false) zones) zones

let validate_stage_light (light : Stage_t.stage_light) =
  let lit intensity (r, g, b) =
    float_positive intensity && (r > 0. || g > 0. || b > 0.)
  in
  let elevation, _ = light.sun in
  fst light.fog < snd light.fog
  (* A negative elevation crosses zero on the way to sunset (+18 degrees).
     The client divides by the tangent of the interpolated elevation. *)
  && float_positive elevation
  && (light.tone_reference <> Some true || float_positive light.moon)
  && (lit light.moon light.moon_colour || lit light.ambient light.ambient_colour)

let validate_drain_warning (w : Stage_t.drain_warning) =
  let dimension n = n > 0 && n <= 16 in
  let rec ordered prev = function
    | [] -> true
    | t :: rest -> t > prev && ordered t rest
  in
  dimension w.eye_rows && dimension w.eye_columns && w.notice_gap_ticks >= 0
  && List.for_all (fun (s : Stage_t.drain_sound) ->
       Float.is_finite s.gain && s.gain >= 0. && s.offset_ticks <> []
       && ordered (-1) s.offset_ticks) w.sounds
;;

(* The rings of a poured stage run from the inner one out: each reaches further than the one before. Every number that says
   how much is a share; a floor's weight is any amount from 0. *)
let validate_pour (rings : Stage_t.pour_ring list) =
  let share n = n >= 0. && n <= 1. in
  let ring (r : Stage_t.pour_ring) =
    List.for_all share [ r.within; r.cover; r.sheet; r.drip; r.torch; r.pool; r.candles ]
    && List.for_all (fun w -> Float.is_finite w && w >= 0.) r.floors
  in
  let rec outward = function
    | (a : Stage_t.pour_ring) :: (b :: _ as rest) -> b.within > a.within && outward rest
    | _ -> true
  in
  List.for_all ring rings && outward rings
;;

let validate_stage_look (look : Stage_t.stage_look option) =
  Option.fold ~none:true ~some:(fun (l : Stage_t.stage_look) ->
    Option.fold ~none:true ~some:(fun xs -> List.length xs = 3) l.grass
    && Option.fold ~none:true ~some:validate_drain_warning l.drain_warning
    && validate_stage_light l.light
    && Option.fold ~none:true ~some:(fun (d : Stage_t.stage_dress) ->
         Option.fold ~none:true ~some:validate_pour d.pour) l.dress
    && Option.fold ~none:true ~some:(fun (b : Stage_t.brazier) -> b.anchors <> []) l.brazier
    && Option.fold ~none:true ~some:(fun (w : Stage_t.water_look) -> w.stretch > 0.) l.water) look


(* The id of a layer of a character's look: lower case letters, digits, '_' and '.', starting with a letter *)
let validate_layer_id (id : string) =
  String.length id > 0
  && String.length id <= 64
  && (match id.[0] with 'a' .. 'z' -> true | _ -> false)
  && String.for_all (function 'a' .. 'z' | '0' .. '9' | '_' | '.' -> true | _ -> false) id
  && not (String.starts_with ~prefix:"." id || String.ends_with ~suffix:"." id)
;;

(* The element an item shows on itself (visual.atd): every kind but Physical has a look *)
let validate_shown_element (element : Effect_t.damage_kind option) =
  match element with
  | Some `Physical -> false
  | None | Some _ -> true
;;

let validate_layer_id_if_some (id : string option) =
  Option.fold ~none:true ~some:validate_layer_id id
;;

(* The id of a model family (the key of its model in a pack): a layer id that may also hold '-' between words
   (the low-poly animal families are named lp-rat, lp-wolf, ...) *)
let validate_model_family (id : string) =
  validate_layer_id (String.map (function '-' -> '_' | c -> c) id)
  && not (String.starts_with ~prefix:"-" id || String.ends_with ~suffix:"-" id)
;;

let validate_model_family_if_some (id : string option) =
  Option.fold ~none:true ~some:validate_model_family id
;;

(* A prop is named by kind (lamp), model key (NTree3) or model id (Octoio:Model:NTree3:1) *)
let validate_prop_name (name : string) =
  String.length name > 0
  && String.length name <= 96
  && String.for_all
       (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '-' | ':' -> true | _ -> false)
       name
;;

let validate_prop_name_if_some (name : string option) =
  Option.fold ~none:true ~some:validate_prop_name name
;;

(* A zone's model keys: at least one, each a prop name *)
let validate_model_keys_if_some (keys : string list option) =
  Option.fold ~none:true ~some:(fun l -> l <> [] && List.for_all validate_prop_name l) keys
;;

let validate_prop_scale (scale : float option) =
  Option.fold ~none:true ~some:(fun s -> Float.is_finite s && s >= 0.1 && s <= 10.) scale
;;

(* A prop stands on finite coordinates *)
let stage_prop_finite (p : Stage_t.stage_prop) =
  Float.is_finite p.x && Float.is_finite p.z && Option.fold ~none:true ~some:Float.is_finite p.yaw
;;

(* Scenery stands on finite ground coordinates *)
let validate_stage_props (props : Stage_t.stage_prop list option) =
  Option.fold ~none:true ~some:(List.for_all stage_prop_finite) props
;;

(* The most discs a carried prop's body may have (fey-rs #589): each is a collider the stage moves every tick, and a
   long cart needs two ([Validate] names a prop over it) *)
let max_carried_bodies = 4

(* A character's carried prop sits at finite coordinates in the character's frame, and each disc of its body sits at
   finite coordinates with a positive finite radius (that each clears its walker is checked with the walker's
   radius, [Validate]) *)
let validate_carried_prop (prop : Character_t.carried_prop option) =
  let body_ok (b : Character_t.carried_body) =
    Float.is_finite b.x && Float.is_finite b.z && Float.is_finite b.radius && b.radius > 0.
  in
  let ok (p : Character_t.carried_prop) =
    Float.is_finite p.x
    && Float.is_finite p.z
    && Option.fold ~none:true ~some:Float.is_finite p.yaw
    && Option.fold ~none:true ~some:(List.for_all body_ok) p.bodies
  in
  Option.fold ~none:true ~some:ok prop

(* A class lists at least one category, none twice *)
let validate_weapon_class_categories (categories : Weapon_t.weapon_category list) =
  categories <> [] && List.length categories = List.length (List.sort_uniq compare categories)
;;

(* A weapon's off-hand list names only off-hand categories (Shield, Focus), and only a main-hand weapon may list any *)
let validate_weapon_off_hands (w : Weapon_t.weapon) =
  w.off_hands = []
  || (w.hand = `MainHand
     && List.for_all (fun c -> c = `Shield || c = `Focus) w.off_hands
     && List.length w.off_hands = List.length (List.sort_uniq compare w.off_hands))
;;

(* The passives a weapon can roll: at least one, none twice (the odds are even), and no fixed trigger of its own beside
   them. That each key is one of the balance's is checked across the data set. *)
let validate_weapon_passives (w : Weapon_t.weapon) =
  match w.passives with
  | None -> true
  | Some keys ->
    keys <> []
    && List.length keys = List.length (List.sort_uniq compare keys)
    && Option.value w.triggers ~default:[] = []
;;

let validate_purse_bonus (rule : Weapon_t.purse_bonus) =
  rule.gold > 0 && rule.steps > 0 && Float.is_finite rule.damage && rule.damage > 0.
  && String.trim rule.text <> ""
;;

let validate_critical_against (rule : Weapon_t.critical_against) =
  rule.chance > 0. && rule.chance <= 1. && String.trim rule.text <> ""
  && (Option.is_some rule.status <> Option.is_some rule.affliction)
;;

let validate_weapon w =
  let explicit (t : Trigger_t.trigger) =
    not (List.mem t.on [ `Hit; `Crit; `Kill ]) || Option.is_some t.own_basic_attack
  in
  validate_weapon_off_hands w
  && validate_weapon_passives w
  && List.for_all explicit (Option.value ~default:[] w.triggers)
;;


(* `crypt.hollow_nest`: lower case words joined by dots and underscores *)
let prefab_id_regex = Re.Perl.compile_pat "^[a-z0-9]+(\\.[a-z0-9_]+)+$"
let validate_prefab_id (id : string) = Re.execp prefab_id_regex id

(* Achievements: a condition names a ledger metric (a lower case snake id; the Rust side checks that it exists in
   fey_core::ledger::METRICS) and optionally a subject, by entity or by tag, never both. *)
let achievement_metric_key_regex = Re.Perl.compile_pat "^[a-z][a-z0-9_]{1,47}$"
let achievement_metric_key (k : string) = Re.execp achievement_metric_key_regex k
let achievement_subject_tag_regex = Re.Perl.compile_pat "^[A-Za-z0-9_@]{1,64}$"
let achievement_subject_tag (t : string) = Re.execp achievement_subject_tag_regex t

let achievement_subject_tag_if_some (t : string option) =
  Option.fold ~none:true ~some:achievement_subject_tag t
;;

let rec achievement_condition_ok (c : Achievement_t.achievement_condition_internal) =
  match c with
  | `Stat { subject; subject_tag; _ } -> subject = None || subject_tag = None
  | `All { children; _ } | `Any { children; _ } ->
    List.for_all achievement_condition_ok children
;;

(* An unlock's target is an entity of the pool its kind fills. *)
let achievement_unlock_ok (u : Achievement_t.unlock) =
  let target_is types = List.mem u.target.entity_type types in
  match u.kind with
  | `ItemPool -> target_is [ `Equipment; `Weapon ]
  | `WeaponClass -> target_is [ `WeaponClass ]
  | `SkillPool -> target_is [ `Skill ]
  | `Tier -> target_is [ `QuestDifficulty ]
  | `Curse -> target_is [ `Curse ]
;;

let validate_achievement (a : Achievement_t.achievement_def) =
  achievement_condition_ok a.condition && List.for_all achievement_unlock_ok a.rewards
;;

let validate_completion_cue = function
  | None | Some (`YardBell | `SilkPuff) -> true
  | Some `FenceBreak -> false
;;

let validate_opening_cue = function
  | None | Some `FenceBreak -> true
  | Some (`YardBell | `SilkPuff) -> false
;;
