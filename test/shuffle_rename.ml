(* Exercise the complete sibling dataset in memory. Only the Status changes identity:
   the skill of the same name and references to that skill must survive. *)
open Gamedata

let old_id = "Octoio:Status:SoulShuffle:1"
let new_id = "Octoio:Status:Rotation:1"

let rec rename (json : Yojson.Safe.t) =
  match json with
  | `Assoc fields when List.assoc_opt "id" fields = Some (`String old_id) ->
    `Assoc
      (List.map
         (function
           | "id", _ -> "id", `String new_id
           | "key", _ -> "key", `String "Rotation"
           | field -> field)
         fields)
  | `Assoc fields -> `Assoc (List.map (fun (key, value) -> key, rename value) fields)
  | `List items -> `List (List.map rename items)
  | other -> other
;;

let () =
  let dataset =
    match Processing.generate_dataset Config.Constants.json_folder with
    | Ok dataset -> dataset
    | Error _ -> failwith "Invalid source dataset"
  in
  let rewrite (file, definition) =
    let renamed =
      Data.Entity_j.string_of_entity_definition_internal definition
      |> Yojson.Safe.from_string |> rename |> Yojson.Safe.to_string
      |> Data.Entity_j.entity_definition_internal_of_string
    in
    if Data.Entity_v.validate_entity_definition_internal [] renamed <> None
    then failwith ("Invalid definition after rename: " ^ file);
    let path =
      if (Dataset.entity_reference_of_entity_definition renamed).id = new_id
      then Filename.concat (Filename.dirname file) "rotation.status.json"
      else file
    in
    path, renamed
  in
  let renamed = { dataset with definitions = List.map rewrite dataset.definitions } in
  let check_ids references =
    let ids = List.map (fun (r : Data.Common_t.entity_reference) -> r.id) references in
    assert (List.mem new_id ids && not (List.mem old_id ids));
    assert (List.mem "Octoio:Skill:SoulShuffle:1" ids)
  in
  check_ids (Dataset.extract_entity_reference_definition renamed);
  check_ids (Dataset.extract_entity_reference renamed);
  assert (Dataset.unreached_entities renamed = []);
  let checked = Processing.post_process renamed |> Dataset.generate_indices in
  List.iter (fun (e : Dataset.dataset_error) -> Validate.print_validation_error e.error) checked.errors;
  if Dataset.contains_error checked then failwith "Renamed Shuffle failed validation"
;;
