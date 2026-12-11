(* Configuration file reader *)
let read_config_value key default_value =
  try
    let config_file = "fey-data.config" in
    let ic = open_in config_file in
    let rec find_key () =
      try
        let line = input_line ic in
        let trimmed = String.trim line in
        if String.length trimmed > 0 && trimmed.[0] <> '#' then
          match String.split_on_char '=' trimmed with
          | [k; v] when String.trim k = key -> Some (String.trim v |> fun s -> if String.length s > 1 && s.[0] = '"' && s.[String.length s - 1] = '"' then String.sub s 1 (String.length s - 2) else s)
          | _ -> find_key ()
        else
          find_key ()
      with End_of_file -> None
    in
    let result = find_key () in
    close_in ic;
    match result with
    | Some value -> value
    | None -> default_value
  with
  | Sys_error _ -> default_value
;;

(* The sibling repos. fey-data finds fey-rs and fey-assets beside it: a configured path
   "../<repo>/<rest>" names the sibling [repo] of this checkout, which is the first directory of
   [sibling_places] that exists. 1. "../<repo>" (the classic layout); 2. "../../<repo>/<name>", the
   worktree of the same name when this checkout is a worktree under worktrees/fey-data/<name>;
   3. "../../../<repo>", the main checkout, when that repo has no worktree of this name. *)
let sibling_places ~name repo =
  let up n = List.fold_left Filename.concat ".." (List.init (n - 1) (fun _ -> "..")) in
  [ Filename.concat (up 1) repo
  ; Filename.concat (Filename.concat (up 2) repo) name
  ; Filename.concat (up 3) repo
  ]
;;

(* The place of [repo] relative to [checkout] (an absolute directory), or the error naming the
   three places looked at *)
let find_sibling ~checkout repo =
  let places = sibling_places ~name:(Filename.basename checkout) repo in
  let is_dir place =
    let path = Filename.concat checkout place in
    Sys.file_exists path && Sys.is_directory path
  in
  match List.find_opt is_dir places with
  | Some place -> Ok place
  | None ->
    Error
      (Printf.sprintf
         "No %s checkout found for %s: looked at %s"
         repo
         checkout
         (String.concat ", " places))
;;

(* "../<repo>/<rest>" is a path into the sibling [repo] *)
let sibling_of_path path =
  match String.split_on_char '/' path with
  | ".." :: repo :: rest when repo <> "" && repo <> "." && repo <> ".." -> Some (repo, rest)
  | _ -> None
;;

let configured key default = read_config_value key default

let json_path = configured "json_path" "../fey-rs/data/json"
let media_path = configured "media_path" "../fey-assets/game-media"
let entity_index_path =
  configured "entity_index_path" "../fey-rs/data/entity-reference-indices.json"
;;
let rust_path = configured "rust_output_path" "../fey-rs/crates/fey_data/src/generated"
let coverage_allowlist_path = configured "coverage_allowlist_path" "coverage-allowlist.txt"
let data_stamp_path = configured "data_stamp_path" "../fey-rs/data/data-stamp.txt"
let pipeline_reads_path =
  configured "pipeline_reads_path" "../fey-assets/pipeline/data-reads.txt"
;;

(* Every sibling the configured paths name, with where it was found (printed once by gamedata) *)
let siblings =
  let checkout = Sys.getcwd () in
  [ json_path; media_path; entity_index_path; rust_path; coverage_allowlist_path; data_stamp_path;
    pipeline_reads_path ]
  |> List.filter_map sibling_of_path
  |> List.map fst
  |> List.sort_uniq compare
  |> List.map (fun repo -> (repo, find_sibling ~checkout repo))
;;

(* A configured path with its sibling resolved; as written when the sibling is missing (gamedata
   stops on that error first) *)
let resolve path =
  match sibling_of_path path with
  | None -> path
  | Some (repo, rest) ->
    (match List.assoc_opt repo siblings with
     | Some (Ok place) -> List.fold_left Filename.concat place rest
     | Some (Error _) | None -> path)
;;

(* Configuration constants: every path is relative to the fey-data folder *)
let json_folder = resolve json_path

(* The media files (images, audio, models) the entity JSON names; validation checks they exist *)
let media_folder = resolve media_path

let entity_reference_indices_file = resolve entity_index_path
let rust_output_path = resolve rust_path

(* Dataset paths are kept from the first "/json" on *)
let json_sub_folder = "/json"

(* Schema variants and optional fields no entity uses yet, each with a reason (the coverage check) *)
let coverage_allowlist_file = resolve coverage_allowlist_path

(* What `gamedata` ran against: the stamp of the json folder, written beside the index (see data_stamp.ml) *)
let data_stamp_file = resolve data_stamp_path

(* The schema fields the fey-assets scripts read and the game does not, each with its reader
   (fey-assets `pipeline/data-reads.txt`, checked by gamedata) *)
let pipeline_reads_file = resolve pipeline_reads_path
