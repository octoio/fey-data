(* What only a called body can do (fey-rs #902): hear whoever called it finish a cast ([SummonerCastFinish]), and keep a
   skill for enemies that cast ([Character.at_casters]), which only the brain of a summon reads. On anybody else, or on
   an item, they would silently do nothing. *)

open Data.Entity_t

let json definition =
  Yojson.Safe.from_string (Data.Entity_j.string_of_entity_definition_internal definition)
;;

(* Every value of the field [name] below [json] *)
let rec values name (json : Yojson.Safe.t) =
  match json with
  | `Assoc fields ->
    List.concat_map (fun (key, value) -> (if key = name then [ value ] else []) @ values name value) fields
  | `List items -> List.concat_map (values name) items
  | _ -> []
;;

let id_of (json : Yojson.Safe.t) =
  match json with
  | `Assoc fields ->
    (match List.assoc_opt "id" fields with
     | Some (`String id) -> Some id
     | _ -> None)
  | _ -> None
;;

(* The characters a Summon node ([summon_entity]) or a trigger ([summon.character]) calls *)
let called (definitions : entity_definition_internal list) =
  List.concat_map
    (fun definition ->
      let json = json definition in
      let by_trigger = List.concat_map (values "character") (values "summon" json) in
      List.filter_map id_of (values "summon_entity" json @ by_trigger))
    definitions
;;

let error_messages (definitions : entity_definition_internal list) =
  let called = called definitions in
  let skills_of_called =
    List.concat_map
      (fun (definition : entity_definition_internal) ->
        match definition with
        | `Character { id; entity; _ } when List.mem id called ->
          List.map (fun (skill : Data.Common_t.entity_reference) -> skill.id) entity.skills
        | _ -> [])
      definitions
  in
  let hears definition =
    List.mem (`String "SummonerCastFinish") (values "on" (json definition))
  in
  List.concat_map
    (fun (definition : entity_definition_internal) ->
      match definition with
      | `Character { id; key; entity; _ }
        when Option.is_some entity.at_casters && not (List.mem id called) ->
        [ Printf.sprintf "Character %s has a skill at_casters, but nothing calls it: only a summon reads it" key ]
      | `Skill { id; _ } when List.mem id skills_of_called -> []
      | _ when hears definition ->
        [ Printf.sprintf
            "%s has a trigger on SummonerCastFinish: only a skill of a character something calls hears its summoner"
            (Data.Common_j.string_of_entity_reference
               (Dataset.entity_reference_of_entity_definition definition))
        ]
      | _ -> [])
    definitions
;;
