(* One status per meaning, named and pictured for what it does to the character (fey-rs #427).
   - A status's title is never the name of a stat ("Damage Taken", "Movement Speed"): a player reads what
     happened to the character, not the mechanism. A stat's name is its key, its title or its display label, read without case,
     spaces or a trailing "Modifier".
   - A StatChange status is applied one way only, as a gain or as a loss of its stat (the sign of its
     scalers, read against the stat's [lower_is_better]), and its picture family agrees: a [buff/] effect for
     a gain, a [debuff/] one for a loss. The same status on a protection and on a weakness is two meanings. *)

open Data.Entity_t

let letters_only name =
  String.lowercase_ascii name
  |> String.to_seq
  |> Seq.filter (fun c -> c >= 'a' && c <= 'z')
  |> String.of_seq
;;

(* "Damage Taken Modifier", "DamageTakenModifier" and "Damage Taken" all read "damagetaken" *)
let stat_name_reading name =
  let reading = letters_only name in
  let suffix = "modifier" in
  let cut = String.length reading - String.length suffix in
  if cut > 0 && String.sub reading cut (String.length suffix) = suffix
  then String.sub reading 0 cut
  else reading
;;

let stats definitions =
  List.filter_map
    (fun (definition : entity_definition_internal) ->
      match definition with
      | `Stat { key; entity; _ } -> Some (key, entity)
      | _ -> None)
    definitions
;;

let statuses definitions =
  List.filter_map
    (fun (definition : entity_definition_internal) ->
      match definition with
      | `Status { id; key; entity; _ } -> Some (id, key, entity)
      | _ -> None)
    definitions
;;

let title_error_messages definitions =
  let stat_readings =
    List.concat_map
      (fun (key, (stat : Data.Stat_t.stat)) ->
        List.filter_map
          Fun.id
          [ Some (stat_name_reading key, key);
            Some (stat_name_reading stat.metadata.title, key);
            Option.map (fun label -> stat_name_reading label, key) stat.display.label
          ])
      (stats definitions)
  in
  List.filter_map
    (fun (_, key, (status : Data.Status_t.status)) ->
      match List.assoc_opt (stat_name_reading status.metadata.title) stat_readings with
      | Some stat ->
        Some
          (Printf.sprintf
             "Status %s is titled \"%s\", the name of the stat %s: title it for what happens to the character"
             key
             status.metadata.title
             stat)
      | None -> None)
    (statuses definitions)
;;

let number = function
  | `Float f -> Some f
  | `Int i -> Some (float_of_int i)
  | _ -> None
;;

(* +1 when every scaler base is positive, -1 when every one is negative, else the application has no sign *)
let sign_of_scalers scalers =
  let bases =
    List.filter_map
      (function
        | `Assoc fields -> Option.bind (List.assoc_opt "base" fields) number
        | _ -> None)
      scalers
  in
  if bases <> [] && List.for_all (fun b -> b > 0.) bases
  then Some 1
  else if bases <> [] && List.for_all (fun b -> b < 0.) bases
  then Some (-1)
  else None
;;

(* Every application of a status in the data, whatever carries it (a skill node, a trigger, a projectile, an
   enrage): a JSON object with scalers and a status reference. *)
let rec applications (json : Yojson.Safe.t) =
  match json with
  | `Assoc fields ->
    let here =
      match List.assoc_opt "scalers" fields, List.assoc_opt "status" fields with
      | Some (`List scalers), Some (`Assoc reference) ->
        (match List.assoc_opt "id" reference, sign_of_scalers scalers with
         | Some (`String id), Some sign -> [ id, sign ]
         | _ -> [])
      | _ -> []
    in
    here @ List.concat_map (fun (_, value) -> applications value) fields
  | `List items -> List.concat_map applications items
  | _ -> []
;;

let all_applications definitions =
  List.concat_map
    (fun definition ->
      applications
        (Yojson.Safe.from_string (Data.Entity_j.string_of_entity_definition_internal definition)))
    definitions
;;

(* The family of an effect key: "buff" in "buff/haste" *)
let picture_family (status : Data.Status_t.status) =
  Option.map
    (fun (vfx : Data.Vfx_t.status_vfx) -> List.hd (String.split_on_char '/' vfx.effect))
    status.vfx
;;

let direction_error_messages definitions applied =
  let lower_is_better stat =
    List.find_map
      (fun (_, (s : Data.Stat_t.stat)) ->
        if s.stat_type = stat then Some s.display.lower_is_better else None)
      (stats definitions)
  in
  List.concat_map
    (fun (id, key, (status : Data.Status_t.status)) ->
      match status.mechanic with
      | `StatChange { stat; _ } ->
        let gains =
          List.sort_uniq
            compare
            (List.filter_map
               (fun (applied_id, sign) ->
                 if applied_id <> id
                 then None
                 else Some ((sign > 0) <> Option.value (lower_is_better stat) ~default:false))
               applied)
        in
        let family = picture_family status in
        if List.length gains > 1
        then
          [ Printf.sprintf
              "Status %s is applied both as a gain and as a loss: one status per meaning"
              key
            ]
        else (
          match gains, family with
          | [ true ], Some "debuff" | [ false ], Some "buff" ->
            [ Printf.sprintf
                "Status %s is applied as a %s but its picture is a %s effect"
                key
                (if List.hd gains then "gain" else "loss")
                (Option.get family)
            ]
          | _ -> [])
      | `DamageDealt { factor; _ } ->
        let own =
          if List.mem_assoc id applied
          then
            [ Printf.sprintf
                "Status %s is applied with scalers: the factor on damage dealt is the status's own"
                key
            ]
          else []
        in
        let picture =
          match factor > 1., picture_family status with
          | true, Some "debuff" | false, Some "buff" ->
            [ Printf.sprintf "Status %s: its picture says the opposite of its factor on damage dealt" key ]
          | _ -> []
        in
        own @ picture
      | _ -> [])
    (statuses definitions)
;;

(* The walk finds applications by the shape of the data; should a schema change hide them all, the rule would
   pass for ever, so a dataset with StatChange statuses and no application found fails instead. *)
let blind_walk_error_messages definitions applied =
  let stat_changes =
    List.exists
      (fun (_, _, (status : Data.Status_t.status)) ->
        match status.mechanic with
        | `StatChange _ -> true
        | _ -> false)
      (statuses definitions)
  in
  if stat_changes && applied = []
  then
    [ "Status check: StatChange statuses exist but no application of any status was found: the walk in lib/status_check.ml no longer matches the schema"
    ]
  else []
;;

(* Every status id in [json] applied with a Chrono duration of its own: a JSON object with a status reference and
   durations (a skill's or a trigger's status effect, a ground zone's effect, a flanker's arrival). *)
let rec chrono_applications (json : Yojson.Safe.t) =
  match json with
  | `Assoc fields ->
    let here =
      match List.assoc_opt "durations" fields, List.assoc_opt "status" fields with
      | Some (`List durations), Some (`Assoc reference) ->
        let chrono =
          List.exists
            (function
              | `Assoc d -> List.assoc_opt "type" d = Some (`String "Chrono")
              | _ -> false)
            durations
        in
        (match List.assoc_opt "id" reference with
         | Some (`String id) when chrono -> [ id ]
         | _ -> [])
      | _ -> []
    in
    here @ List.concat_map (fun (_, value) -> chrono_applications value) fields
  | `List items -> List.concat_map chrono_applications items
  | _ -> []
;;

(* A status that owns its duration (#559) lasts the same whatever applies it: no application of it, in any file,
   carries a Chrono duration of its own. *)
let owned_duration_error_messages (files : (string * entity_definition_internal) list) =
  let owned =
    List.filter_map
      (fun (id, key, (status : Data.Status_t.status)) ->
        Option.map (fun seconds -> id, (key, seconds)) status.duration)
      (statuses (List.map snd files))
  in
  List.concat_map
    (fun (file, definition) ->
      chrono_applications
        (Yojson.Safe.from_string (Data.Entity_j.string_of_entity_definition_internal definition))
      |> List.sort_uniq compare
      |> List.filter_map (fun id ->
        Option.map
          (fun (key, seconds) ->
            Printf.sprintf
              "%s applies status %s with a Chrono duration of its own: %s lasts %g s whatever applies it, remove the application's Chrono duration"
              file
              key
              key
              seconds)
          (List.assoc_opt id owned)))
    files
;;

(* Every status id in [json] applied with a drain: a JSON object with a status reference and a drain. *)
let rec draining_applications (json : Yojson.Safe.t) =
  match json with
  | `Assoc fields ->
    let here =
      match List.assoc_opt "drain" fields, List.assoc_opt "status" fields with
      | Some share, Some (`Assoc reference) when share <> `Null ->
        (match List.assoc_opt "id" reference with
         | Some (`String id) -> [ id ]
         | _ -> [])
      | _ -> []
    in
    here @ List.concat_map (fun (_, value) -> draining_applications value) fields
  | `List items -> List.concat_map draining_applications items
  | _ -> []
;;

(* A drain heals by what the ticks of the application take (fey-rs#803): a status that ticks no damage takes
   nothing. *)
let drain_error_messages (files : (string * entity_definition_internal) list) =
  let dry =
    List.filter_map
      (fun (id, key, (status : Data.Status_t.status)) ->
        match status.mechanic with
        | `HitOverTime { hit = `Damage; _ } -> None
        | _ -> Some (id, key))
      (statuses (List.map snd files))
  in
  List.concat_map
    (fun (file, definition) ->
      draining_applications
        (Yojson.Safe.from_string (Data.Entity_j.string_of_entity_definition_internal definition))
      |> List.sort_uniq compare
      |> List.filter_map (fun id ->
        Option.map
          (Printf.sprintf
             "%s applies status %s with a drain, but it ticks no damage: there is nothing to drain"
             file)
          (List.assoc_opt id dry)))
    files
;;

(* A control status (Control, CrowdControl) lives by the application's durations: the sim's control ticks and
   diminishing returns read them, so such a status owns no duration (#559). *)
let control_duration_error_messages definitions =
  List.filter_map
    (fun (_, key, (status : Data.Status_t.status)) ->
      match status.mechanic, status.duration with
      | (`Control _ | `CrowdControl _), Some seconds ->
        Some
          (Printf.sprintf
             "Status %s is a control status and owns a duration (%g s): a control status lasts what its application gives it, remove its duration"
             key
             seconds)
      | _ -> None)
    (statuses definitions)
;;

(* Missing or mismatched references are reported by Validate.validate_entity_definitions. *)
let release_status_error_messages definitions =
  let targets = statuses definitions in
  List.filter_map
    (fun (definition : entity_definition_internal) -> match definition with
      | `Skill { key; entity = { releases_status = Some target; _ }; _ } ->
        (match List.find_opt (fun (id, _, _) -> id = target.id) targets with
         | None | Some (_, _, { mechanic = `Control { mode = `Dominate; _ }; _ }) -> None
         | Some _ ->
           Some
             (Printf.sprintf
                "Skill %s: releases_status %s must be a Dominate control"
                key
                target.id))
      | _ -> None)
    definitions
;;

(* The status ids of every list of marks in [json] (trigger.atd, trigger_imbue) *)
let rec imbue_marks (json : Yojson.Safe.t) =
  match json with
  | `Assoc fields ->
    let here =
      match List.assoc_opt "imbue" fields with
      | Some (`Assoc imbue) ->
        (match List.assoc_opt "marks" imbue with
         | Some (`List marks) ->
           [ List.filter_map
               (function
                 | `Assoc reference ->
                   (match List.assoc_opt "id" reference with
                    | Some (`String id) -> Some id
                    | _ -> None)
                 | _ -> None)
               marks
           ]
         | _ -> [])
      | _ -> []
    in
    here @ List.concat_map (fun (_, value) -> imbue_marks value) fields
  | `List items -> List.concat_map imbue_marks items
  | _ -> []
;;

(* A mark says which element a cast left: it has a kind that is one, no other mark of its list has the same, and it
   stays until the next element, so it owns no duration and does not fade. *)
let imbue_error_messages (files : (string * entity_definition_internal) list) =
  let known = statuses (List.map snd files) in
  let marks_of ids = List.filter (fun (id, _, _) -> List.mem id ids) known in
  let problems file ids =
    let marks = marks_of ids in
    let kinds = List.filter_map (fun (_, _, (s : Data.Status_t.status)) -> s.kind) marks in
    List.filter_map
      (fun (_, key, (s : Data.Status_t.status)) ->
        let error reason = Some (Printf.sprintf "%s leaves the mark %s, %s" file key reason) in
        match s.kind with
        | None | Some `Physical -> error "which has no element (its kind)"
        | Some kind when List.length (List.filter (( = ) kind) kinds) > 1 -> error "whose element another mark has too"
        | Some _ when Option.is_some s.duration || s.stack.decay = Some true ->
          error "which ends by itself: a mark stays until another element takes its place"
        | Some _ -> None)
      marks
  in
  List.concat_map
    (fun (file, definition) ->
      Yojson.Safe.from_string (Data.Entity_j.string_of_entity_definition_internal definition)
      |> imbue_marks
      |> List.concat_map (problems file))
    files
;;

(* Only a healing status with its own duration has a known number of ticks to divide a heal among. *)
let shared_heal_errors files =
  let known = statuses (List.map snd files) in
  let check file id =
    match List.find_opt (fun (known, _, _) -> known = id) known with
    | None -> []
    | Some (_, key, (s : Data.Status_t.status)) ->
      (match s.mechanic, s.duration with
       | `HitOverTime { hit = `Heal; tick_rate; _ }, Some duration
         when tick_rate > 0. && duration >= tick_rate && s.target_health_share = None
              && s.stack.decay <> Some true && s.stack.scaling_strategy = `Additive -> []
       | _ -> [ Printf.sprintf "%s: heal_share needs additive healing ticks with a duration on %s" file key ])
  in
  let rec visit file = function
    | `Assoc fields ->
      let here =
        match List.assoc_opt "heal_share" fields, List.assoc_opt "status" fields with
        | Some _, Some application ->
          (match Yojson.Safe.Util.(application |> member "status" |> member "id") with
           | `String id -> check file id
           | _ -> [])
        | _ -> []
      in
      here @ List.concat_map (fun (_, json) -> visit file json) fields
    | `List items -> List.concat_map (visit file) items
    | _ -> []
  in
  List.concat_map (fun (file, def) ->
    visit file (Yojson.Safe.from_string (Data.Entity_j.string_of_entity_definition_internal def))) files
;;

(* The status ids that a collapse names in [json] (trigger.atd, trigger_collapse) *)
let rec collapsed (json : Yojson.Safe.t) =
  match json with
  | `Assoc fields ->
    let here =
      match List.assoc_opt "collapse" fields with
      | Some (`Assoc collapse) ->
        (match List.assoc_opt "status" collapse with
         | Some (`Assoc reference) ->
           (match List.assoc_opt "id" reference with
            | Some (`String id) -> [ id ]
            | _ -> [])
         | _ -> [])
      | _ -> []
    in
    here @ List.concat_map (fun (_, value) -> collapsed value) fields
  | `List items -> List.concat_map collapsed items
  | _ -> []
;;

(* What a collapse deals is what the stacks had left, so the status ticks damage for a time of its own. *)
let collapse_error_messages (files : (string * entity_definition_internal) list) =
  let known = statuses (List.map snd files) in
  let problem file id =
    match List.find_opt (fun (known, _, _) -> known = id) known with
    | None -> None
    | Some (_, key, (s : Data.Status_t.status)) ->
      let error reason = Some (Printf.sprintf "%s collapses %s, %s" file key reason) in
      (match s.mechanic with
       | `HitOverTime { hit = `Damage; _ } ->
         if Option.is_none s.duration
         then error "which owns no duration: what is left of it is not known"
         else if s.stack.decay = Some true
         then error "which fades: what is left of it is not known"
         else None
       | _ -> error "which ticks no damage")
  in
  List.concat_map
    (fun (file, definition) ->
      Yojson.Safe.from_string (Data.Entity_j.string_of_entity_definition_internal definition)
      |> collapsed
      |> List.filter_map (problem file))
    files
;;

(* Only item triggers use the strength of the status. A prefix, skill or monster can
   apply the same wound at a strength of its own. *)
let passive_strength_error_messages files =
  let known = statuses (List.map snd files) in
  let item_triggers (definition : entity_definition_internal) =
    match definition with
    | `Weapon w -> Option.value ~default:[] w.entity.triggers
    | `Equipment e -> Option.value ~default:[] e.entity.triggers
    | `Balance b -> List.concat_map (fun (p : Data.Balance_t.passive) -> p.triggers) b.entity.passives
    | _ -> []
  in
  let problem file (effect : Data.Trigger_t.trigger_effect) =
    match effect.status with
    | None -> None
    | Some s ->
      let id = s.status.id in
      (match List.find_opt (fun (other, _, _) -> id = other) known with
       | Some (_, key, status) when Option.is_some status.passive_strength && s.scalers <> [] ->
         Some (Printf.sprintf "%s gives %s a strength of its own: remove the item’s scalers" file key)
       | Some (_, key, status) when Option.value ~default:1 effect.stacks > status.stack.size
                                    && status.stack.accumulate <> Some true ->
         Some (Printf.sprintf "%s applies too many stacks of %s" file key)
       | _ -> None)
  in
  List.concat_map
    (fun (file, definition) ->
      item_triggers definition
      |> List.concat_map (fun (t : Data.Trigger_t.trigger) -> List.filter_map (problem file) t.effects))
    files
;;

let error_messages files =
  let definitions = List.map snd files in
  let applied = all_applications definitions in
  title_error_messages definitions
  @ blind_walk_error_messages definitions applied
  @ direction_error_messages definitions applied
  @ owned_duration_error_messages files
  @ passive_strength_error_messages files
  @ drain_error_messages files
  @ control_duration_error_messages definitions
  @ release_status_error_messages definitions
  @ imbue_error_messages files
  @ collapse_error_messages files
  @ shared_heal_errors files
;;
