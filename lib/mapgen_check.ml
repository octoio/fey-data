(* Static checks of map generator specs: a port of fey_core::mapgen::{spec_problems, quest::demands,
   quest::apply_demands} (fey-rs), so a spec that can never be met, or a quest a generated stage cannot
   run, is a build error here and not a surprise at stage entry. The Rust code is the reference: change
   both together (their test cases mirror each other). *)

open Data.Generator_t

let role_name : room_role -> string = function
  | `Entrance -> "entrance"
  | `Combat -> "combat"
  | `Ambush -> "ambush"
  | `Rest -> "rest"
  | `Treasure -> "treasure"
  | `Objective -> "objective"
  | `Boss -> "boss"
  | `Filler -> "filler"
;;

let generator_name : generator_kind -> string = function
  | `Crypt -> "Crypt"
  | `Forest -> "Forest"
  | `Swamp -> "Swamp"
;;

let hard (r : room_requirement) = Option.value r.hard ~default:true
let path (r : room_requirement) : path_rule = Option.value r.path ~default:`Any
let min_spacing (r : room_requirement) = Option.value r.min_spacing ~default:0

let placement (r : room_requirement) =
  Option.value
    r.placement
    ~default:{ farthest = None; min_depth = None; chokepoint = None }
;;

let farthest r = Option.value (placement r).farthest ~default:false
let min_depth r = Option.value (placement r).min_depth ~default:0
let chokepoint r = Option.value (placement r).chokepoint ~default:false

(* The boss rooms a layout has for certain: what the spec's hard requirements ask for *)
let boss_rooms (spec : generator_spec) =
  List.fold_left
    (fun n (r : room_requirement) -> if r.role = `Boss && hard r then n + r.min else n)
    0
    spec.requirements
;;

(* Where a nest may stand on a main path of [rooms] rooms (fey-rs nests::places): the depth its branch leaves the path
   at and the branch's length (0: on the path itself). *)
let nest_places (spec : generator_spec) (nest : room_requirement) rooms =
  let last = rooms - 1 in
  if farthest nest
  then [ last, 0 ]
  else (
    let c = spec.connections in
    let from_to a b = List.init (max 0 (b - a + 1)) (fun i -> a + i) in
    let lengths =
      (if path nest = `Branch then [] else [ 0 ])
      @ if path nest = `MainPath then [] else from_to (max 1 c.branch_len.min) (max 1 c.branch_len.max)
    in
    let deepest =
      if List.exists farthest spec.requirements
      then last - Option.value c.branch_slack ~default:1
      else max_int
    in
    List.concat_map (fun len -> List.map (fun at -> at, len) (from_to 1 (last - 1))) lengths
    |> List.filter (fun (at, len) ->
      at + len >= min_depth nest && (len = 0 || at + len <= deepest)))
;;

(* Why no seed can keep the nests [nests_apart] rooms apart (fey-rs nests::apart_problem): a length of the main path the
   spec allows has no such places for them. The problem names the shortest main path that has. *)
let nests_apart_problem (spec : generator_spec) =
  let nests =
    List.concat_map
      (fun (r : room_requirement) ->
        if r.role = `Boss && hard r then List.init r.min (fun _ -> r) else [])
      spec.requirements
  in
  match spec.nests_apart with
  | Some apart when apart > 0 && Option.is_none spec.maze && List.length nests > 1 ->
    let rec carried left stand rooms =
      match left with
      | [] -> true
      | nest :: rest ->
        List.exists
          (fun (at, len) ->
            List.for_all (fun (o, l) -> abs (at - o) + len + l > apart) stand
            && carried rest ((at, len) :: stand) rooms)
          (nest_places spec nest rooms)
    in
    let rec first ok rooms last =
      if rooms > last then None else if ok rooms then Some rooms else first ok (rooms + 1) last
    in
    let c = spec.connections in
    first (fun rooms -> not (carried nests [] rooms)) c.main_path.min c.main_path.max
    |> Option.map (fun short ->
      Printf.sprintf
        "%d nests %d rooms apart: a main path of %d rooms with branches of at most %d does not carry them, %s"
        (List.length nests)
        apart
        short
        (max 1 c.branch_len.max)
        (match first (carried nests []) short 64 with
         | Some rooms -> Printf.sprintf "%d would" rooms
         | None -> "no length does"))
  | _ -> None
;;

(* The kinds of anchor every room of a role carries: fey-rs layout::role_anchors (role_slots), the reference *)
let role_slots : room_role -> anchor_slot list = function
  | `Entrance -> [ `PlayerSpawn; `EntryPortal ]
  | `Combat | `Ambush -> [ `PackSpawn ]
  | `Rest -> [ `Shrine ]
  | `Treasure -> [ `Chest; `ChestGuard ]
  | `Objective -> [ `ObjectiveZone ]
  | `Boss -> [ `BossSpawn; `ExitPortal ]
  | `Filler -> [ `Marker ]
;;

(* What a maze's centre (its boss room) holds beside its boss's anchors: fey-rs layout::chest_slot_kinds *)
let maze_centre_slots : anchor_slot list = [ `Chest; `ChestGuard ]

let slot_text (s : anchor_slot) =
  let j = Data.Generator_j.string_of_anchor_slot s in
  String.sub j 1 (String.length j - 2)
;;

(* Whether every room of [role] the spec's builder lays carries [slot] (fey-rs slot_in_every_room): the role's own
   anchors; a maze's centre adds the chest; a Crypt or sewer room adds its prefab's slots, so the slot is there when
   every requirement of the role names a prefab that has it (a demand raises the first of them). A pin puts its
   prefab on one room only and guarantees nothing. *)
let slot_in_every_room ~prefab (spec : generator_spec) slot role =
  List.mem slot (role_slots role)
  ||
  if Option.is_some spec.maze
  then role = `Boss && List.mem slot maze_centre_slots
  else (
    let of_role = List.filter (fun (r : room_requirement) -> r.role = role) spec.requirements in
    spec.generator = `Crypt
    && of_role <> []
    && List.for_all
         (fun (r : room_requirement) ->
           match Option.bind r.prefab prefab with
           | Some (_, slots) -> List.mem slot slots
           | None -> false)
         of_role)
;;

(* [prefab] resolves a RoomPrefab reference to the generator kind of the prefab and its slots, None when it does not
   exist *)
let spec_problems
  ~(prefab : Data.Common_t.entity_reference -> (generator_kind * anchor_slot list) option)
  (spec : generator_spec)
  : string list
  =
  let out = ref [] in
  let push s = out := s :: !out in
  let pushf fmt = Printf.ksprintf push fmt in
  let c = spec.connections in
  if c.main_path.min < 2 || c.main_path.min > c.main_path.max
  then
    pushf
      "main path [%d, %d] must be at least 2 rooms with min <= max"
      c.main_path.min
      c.main_path.max;
  if c.loops.min > c.loops.max then pushf "loops [%d, %d]: min > max" c.loops.min c.loops.max;
  if c.branch_len.min > c.branch_len.max
  then pushf "branch length [%d, %d]: min > max" c.branch_len.min c.branch_len.max;
  if Option.value spec.party_size ~default:4 = 0 then push "party size 0";
  (match spec.corridor_body_class with
   | None -> ()
   | Some class_ when List.mem class_ Shared.nav_classes -> ()
   | Some class_ -> pushf "corridor body class %g is not a navigation class" class_);
  let longest = c.main_path.max in
  let farthest_reqs = List.filter farthest spec.requirements in
  if List.length farthest_reqs > 1
  then push "more than one requirement claims the farthest room";
  let saturating_sub a b = if a > b then a - b else 0 in
  List.iter
    (fun (r : room_requirement) ->
      let n = role_name r.role in
      if r.min > r.max then pushf "%s: min %d > max %d" n r.min r.max;
      if farthest r
      then (
        if r.max <> 1 || r.min > 1
        then pushf "%s: the farthest room is one room (min/max must be 1)" n;
        if path r = `Branch
        then pushf "%s: the farthest room is on the main path, not a branch" n;
        if min_depth r + 1 > longest
        then
          pushf
            "%s must be at depth >= %d but the main path has at most %d rooms (depth %d)"
            n
            (min_depth r)
            longest
            (saturating_sub longest 1));
      if chokepoint r && path r <> `MainPath
      then pushf "%s: a chokepoint must be on the main path" n;
      if r.role = `Entrance && (r.min > 1 || r.max <> 1)
      then push "entrance: exactly one";
      (match r.prefab with
       | None -> ()
       | Some p ->
         (match Option.map fst (prefab p) with
          | None -> pushf "%s: unknown prefab %s" n p.key
          | Some kind when kind <> spec.generator ->
            pushf "%s: prefab %s is not a %s prefab" n p.key (generator_name spec.generator)
          | Some _ -> ()));
      if path r = `MainPath && hard r && (not (farthest r)) && r.min > 0
      then (
        let inner_max = saturating_sub longest 2 in
        let last_slot = saturating_sub longest 2 in
        if min_depth r > last_slot
        then
          pushf
            "%s must be at depth >= %d on the main path, whose last free slot is depth %d"
            n
            (min_depth r)
            last_slot;
        let needed = max (min_depth r) 1 + ((r.min - 1) * max (min_spacing r) 1) in
        if needed > max inner_max 1 && r.min > 1
        then
          pushf
            "%s: %d rooms %d apart from depth %d need a main path of %d rooms, at most %d"
            n
            r.min
            (max (min_spacing r) 1)
            (max (min_depth r) 1)
            (needed + 2)
            longest))
    spec.requirements;
  let main_hard =
    List.fold_left
      (fun acc (r : room_requirement) ->
        if hard r && path r = `MainPath && (not (farthest r)) && r.role <> `Entrance
        then acc + r.min
        else acc)
      0
      spec.requirements
  in
  let inner = saturating_sub longest (if farthest_reqs = [] then 1 else 2) in
  if main_hard > inner
  then
    pushf
      "the main path needs %d required rooms between the entrance and the end, but has at \
       most %d"
      main_hard
      inner;
  List.iter
    (fun (pin : pinned_prefab) ->
      (match Option.map fst (prefab pin.prefab) with
       | None -> pushf "pinned: unknown prefab %s" pin.prefab.key
       | Some kind when kind <> spec.generator ->
         pushf
           "pinned: prefab %s is not a %s prefab"
           pin.prefab.key
           (generator_name spec.generator)
       | Some _ -> ());
      let can =
        pin.role = `Entrance
        || pin.role = spec.fill
        || List.exists
             (fun (r : room_requirement) -> r.role = pin.role && r.max > 0)
             spec.requirements
      in
      if not can
      then
        pushf
          "pinned prefab %s needs a %s room but no requirement makes one"
          pin.prefab.key
          (role_name pin.role))
    (Option.value spec.pinned ~default:[]);
  (match spec.par with
   | Some { boss_path = { min; max }; _ } when min < 0. || min > max ->
     pushf "par boss_path [%g, %g]: needs 0 <= min <= max" min max
   | _ -> ());
  (match Option.bind spec.par (fun (p : par_rule) -> p.tour) with
   | Some { min; max } when min < 0. || min > max ->
     pushf "par tour [%g, %g]: needs 0 <= min <= max" min max
   | _ -> ());
  Option.iter push (nests_apart_problem spec);
  if Option.is_some spec.gates && spec.generator <> `Crypt
  then push "only a Crypt generator places gates";
  if Option.is_some spec.sewer
  then (
    if spec.generator <> `Crypt then push "only a Crypt generator is a sewer";
    match spec.gates with
    | Some { shortcuts = false; locked = Some _ } -> ()
    | _ -> push "a sewer has a locked gate (its sluice) and no shortcut gates (loops are fords)");
  if Option.is_some spec.maze
  then (
    if spec.generator <> `Crypt then push "only a Crypt generator is a maze";
    if Option.is_some spec.sewer || Option.is_some spec.gates
    then push "a maze has no sewer and no gates";
    List.iter
      (fun (r : room_requirement) ->
        match r.role with
        | (`Entrance | `Boss) when r.min <> 1 || r.max <> 1 ->
          pushf "a maze has exactly one %s room" (role_name r.role)
        | `Entrance | `Boss | `Combat -> ()
        | other -> pushf "a maze has no %s room" (role_name other))
      spec.requirements);
  if Option.is_some spec.water && spec.generator = `Crypt
  then push "only a Forest or a Swamp generator has water rules";
  if Option.is_some spec.wildlife && spec.generator <> `Forest
  then push "only a Forest generator has wildlife rules";
  (* A builder limitation, not a theme rule: only the Forest builder has a place for a pack guarding a room
     (fey-rs forest::guard_anchor, in the clearing on the side the party comes in from); the Crypt, maze, sewer
     and Swamp builders place none, so a guarded room of theirs would be counted for packs and stand empty *)
  let guarded (r : room_requirement) = Option.bind r.tags (fun (t : room_tags) -> t.guard) = Some true in
  if List.exists guarded spec.requirements && spec.generator <> `Forest
  then push "only a Forest generator places guard packs";
  (* a role with a pack of its own would lay a second pack spawn of the same name *)
  List.iter
    (fun (r : room_requirement) ->
      if guarded r && List.mem `PackSpawn (role_slots r.role)
      then pushf "%s rooms have their own pack: guard is for a room without one" (role_name r.role))
    spec.requirements;
  let slot_rooms = Option.value spec.slot_rooms ~default:[] in
  let rec twice = function
    | [] -> false
    | (a : slot_room) :: rest -> List.exists (fun (b : slot_room) -> b.slot = a.slot) rest || twice rest
  in
  if twice slot_rooms then push "slot_rooms names a slot twice";
  (* The Swamp builder places the shrine on the boss island itself; no other builder places a slot itself *)
  let swamp_shrine : slot_room = { slot = `Shrine; role = None } in
  if spec.generator = `Swamp && not (List.mem swamp_shrine slot_rooms)
  then push "a Swamp places its shrine itself: slot_rooms lists Shrine with no role";
  if List.exists
       (fun (a : slot_room) -> Option.is_none a.role && not (spec.generator = `Swamp && a = swamp_shrine))
       slot_rooms
  then push "only a Swamp's Shrine is a slot the builder places itself";
  List.iter
    (fun (a : slot_room) ->
      match a.role with
      | Some role when not (slot_in_every_room ~prefab spec a.slot role) ->
        pushf "slot_rooms: not every %s room of this generator holds a %s" (role_name role) (slot_text a.slot)
      | _ -> ())
    slot_rooms;
  List.rev !out
;;

(* ---- quest demands ---- *)

let slot_order : anchor_slot -> int = function
  | `PlayerSpawn -> 0
  | `EntryPortal -> 1
  | `PackSpawn -> 2
  | `BossSpawn -> 3
  | `ExitPortal -> 4
  | `Shrine -> 5
  | `Chest -> 6
  | `ObjectiveZone -> 7
  | `TrailSpawn -> 8
  | `WaterSpawn -> 9
  | `Cocoon -> 10
  | `Marker -> 11
  | `Healing -> 12
  | `Lever -> 13
  | `GatePack -> 14
  | `ChestGuard -> 15
  | `CallSpawn -> 16
  | `EntranceLamp -> 17
  | `Brazier -> 18
  | `ForestThicket -> 19
  | `ForestDeepThicket -> 20
  | `Sacrifice -> 21
  | `PatrolLoop -> 22
  | `NestGuard -> 23
  | `Quarter -> 24
;;

type slot_demand =
  { slot : anchor_slot;
    count : int;
    optional : bool
  }

(* Every anchor id a quest names, with true when only optional objectives name it *)
let quest_anchors (quest : Data.Quest_t.quest) : (string * bool) list =
  let table = Hashtbl.create 16 in
  let order = ref [] in
  let note (id : string) opt =
    match Hashtbl.find_opt table id with
    | None ->
      Hashtbl.replace table id opt;
      order := id :: !order
    | Some e -> Hashtbl.replace table id (e && opt)
  in
  let rec walk optional (node : Data.Quest_t.quest_node_internal) =
    match node with
    | `Sequence { children; _ } | `Parallel { children; _ } ->
      List.iter (walk optional) children
    | `Protect { child; _ } -> walk optional child
    | `Wait _ -> ()
    | `Objective { condition; is_optional; _ } ->
      let opt = optional || is_optional in
      (match condition with
       | `LitAtLeast { anchors; _ } ->
         List.iter (fun (a : Data.Common_t.entity_reference) -> note a.id opt) anchors
       | `Channel { anchors; spawns; _ } ->
         List.iter (fun (a : Data.Common_t.entity_reference) -> note a.id opt) anchors;
         List.iter (fun (s : Data.Spawn_t.spawn) -> note s.anchor.id opt) spawns
       | _ -> ())
    | `Action { action; _ } ->
      (match action with
       | `Spawn { spawn; _ } -> note spawn.anchor.id optional
       | `ActivateAnchor { anchor; _ }
       | `DeactivateAnchor { anchor; _ }
       | `QuietArea { anchor; _ }
       | `ActivatePortalToStage { anchor; _ }
       | `ActivatePortalToQuestStage { anchor; _ } -> note anchor.id optional
       | `Call { anchors; _ } ->
         List.iter (fun (a : Data.Common_t.entity_reference) -> note a.id optional) anchors
       | _ -> ())
  in
  walk false quest.root;
  List.rev_map (fun id -> id, Hashtbl.find table id) !order
;;

(* The slot demands of a quest under [bindings] (anchor id -> binding); the anchors no binding maps are Error *)
let demands (quest : Data.Quest_t.quest) (bindings : (string * anchor_binding) list) =
  let by_slot = ref [] in
  let unbound = ref [] in
  List.iter
    (fun (anchor, optional) ->
      match List.assoc_opt anchor bindings with
      | None -> unbound := anchor :: !unbound
      | Some (b : anchor_binding) ->
        let ordinal = Option.value b.ordinal ~default:0 in
        (match List.assoc_opt b.slot !by_slot with
         | None -> by_slot := (b.slot, (ordinal + 1, optional)) :: !by_slot
         | Some (count, opt) ->
           by_slot
           := (b.slot, (max count (ordinal + 1), opt && optional))
              :: List.remove_assoc b.slot !by_slot))
    (quest_anchors quest);
  match List.rev !unbound with
  | _ :: _ as unbound -> Error unbound
  | [] ->
    Ok
      (List.sort (fun a b -> compare (slot_order a.slot) (slot_order b.slot))
         (List.map (fun (slot, (count, optional)) -> { slot; count; optional }) !by_slot))
;;

(* The room role a demanded slot asks for when the spec's [slot_rooms] does not name it *)
let default_role_of_slot : anchor_slot -> room_role option = function
  | `PackSpawn -> Some `Combat
  | `BossSpawn | `ExitPortal -> Some `Boss
  | `Shrine -> Some `Rest
  | `Chest | `ChestGuard -> Some `Treasure
  | `ObjectiveZone -> Some `Objective
  | `PlayerSpawn
  | `EntryPortal
  | `TrailSpawn
  | `WaterSpawn
  | `Cocoon
  | `Marker
  | `Quarter
  | `EntranceLamp
  | `Brazier
  | `Healing
  | `Sacrifice
  | `PatrolLoop
  | `NestGuard
  | `Lever
  | `GatePack
  | `CallSpawn
  | `ForestThicket
  | `ForestDeepThicket -> None
;;

(* The room role a demanded slot asks for, as fey_core's [quest::role_of]: the spec's [slot_rooms] first (the swamp's
   shrine on the boss island, a maze's chest in its centre), else the slot's default (fey-rs #541, #791). *)
let role_of_slot (spec : generator_spec) (slot : anchor_slot) : room_role option =
  match List.find_opt (fun (a : slot_room) -> a.slot = slot) (Option.value spec.slot_rooms ~default:[]) with
  | Some a -> a.role
  | None -> default_role_of_slot slot
;;

let new_requirement role n size : room_requirement =
  { role;
    min = n;
    max = n;
    hard = None;
    size;
    placement = None;
    path = None;
    min_spacing = None;
    prefab = None;
    tags = None;
    weight = None
  }
;;

(* The spec with its requirements raised so the layout carries every demanded anchor; a demanded room becomes hard *)
let apply_demands (spec : generator_spec) (demands : slot_demand list) : generator_spec =
  let apply (spec : generator_spec) d =
    match role_of_slot spec d.slot with
    | None -> spec
    | Some role ->
      let reqs = spec.requirements in
      let have =
        List.fold_left
          (fun acc (r : room_requirement) ->
            (* pack spawns stand in combat, ambush and guarded rooms alike; any other slot only in the rooms of its
               own role (a chest prefab in the combat rooms is in no ambush room) *)
            let counts =
              if d.slot = `PackSpawn
              then
                r.role = `Combat
                || r.role = `Ambush
                || (* a guarded room has a pack of its own (a forest's nest) *)
                Option.bind r.tags (fun (t : room_tags) -> t.guard) = Some true
              else r.role = role
            in
            if hard r && counts then acc + r.min else acc)
          0
          reqs
      in
      let need = d.count in
      if have >= need
      then spec
      else (
        let missing = need - have in
        let raised (r : room_requirement) =
          let min = if hard r then r.min + missing else missing in
          { r with
            min;
            max = Stdlib.max r.max min;
            hard = Some true;
            path = (if d.optional then Some `Branch else r.path)
          }
        in
        let rec first_match = function
          | [] -> None
          | (r : room_requirement) :: rest ->
            if r.role = role then Some (raised r :: rest) else Option.map (fun l -> r :: l) (first_match rest)
        in
        match first_match reqs with
        | Some requirements -> { spec with requirements }
        | None ->
          let r = new_requirement role need `Medium in
          let r =
            if role = `Boss
            then
              { r with
                size = `Huge;
                placement =
                  Some
                    { farthest = Some true;
                      min_depth = None;
                      chokepoint = None
                    };
                path = Some `MainPath
              }
            else r
          in
          let r = if d.optional then { r with path = Some `Branch } else r in
          { spec with requirements = reqs @ [ r ] })
  in
  List.fold_left apply spec demands
;;
