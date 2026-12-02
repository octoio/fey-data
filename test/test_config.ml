(* Config Module Tests - the paths of fey-data.config and their defaults *)

open Alcotest
open Config.Constants

(* Paths are compared with '/' separators so the checks do not depend on the platform *)
let normalize path = Str.global_replace (Str.regexp "\\\\") "/" path

let test_json_folder () =
  check string "json folder" "../fey-rs/data/json" (normalize json_folder)
;;

let test_media_folder () =
  check string "media folder" "../fey-assets/game-media" (normalize media_folder)
;;

let test_entity_reference_indices_file () =
  check
    string
    "index file"
    "../fey-rs/data/entity-reference-indices.json"
    (normalize entity_reference_indices_file);
  check
    bool
    "index file has a .json extension"
    true
    (Filename.check_suffix entity_reference_indices_file ".json")
;;

let test_rust_output_path () =
  check
    string
    "rust output"
    "../fey-rs/crates/fey_data/src/generated"
    (normalize rust_output_path)
;;

(* The index sits next to the JSON folder, where the Rust round-trip test reads it *)
let test_index_next_to_json () =
  check
    string
    "index parent is the json parent"
    (Filename.dirname json_folder)
    (Filename.dirname entity_reference_indices_file)
;;

(* Dataset paths are cut at the first "/json" of the file path *)
let test_json_sub_folder () =
  check string "json_sub_folder" "/json" json_sub_folder;
  check
    string
    "json folder ends with the sub folder name"
    "json"
    (Filename.basename json_folder)
;;

(* The sibling rule (README, "Sibling repos"), on directories made under a fresh temp folder *)
let temp_root =
  let n = ref 0 in
  fun () ->
    incr n;
    let root =
      Filename.concat
        (Filename.get_temp_dir_name ())
        (Printf.sprintf "fey-data-siblings-%d-%d" (Unix.getpid ()) !n)
    in
    root
;;

let rec make_dirs path =
  if not (Sys.file_exists path)
  then (
    make_dirs (Filename.dirname path);
    Sys.mkdir path 0o755)
;;

(* Makes each relative directory under a fresh root and returns the root *)
let layout dirs =
  let root = temp_root () in
  List.iter (fun dir -> make_dirs (Filename.concat root dir)) dirs;
  root
;;

let found = function
  | Ok place -> normalize place
  | Error message -> fail message
;;

let a_sibling_beside_the_checkout_is_used_as_written () =
  let root = layout [ "fey-data"; "fey-rs"; "worktrees/fey-rs/fey-data" ] in
  check
    string
    "the classic sibling"
    "../fey-rs"
    (found (find_sibling ~checkout:(Filename.concat root "fey-data") "fey-rs"))
;;

let a_worktree_finds_the_sibling_worktree_of_the_same_name () =
  let root = layout [ "fey-rs"; "worktrees/fey-data/lake"; "worktrees/fey-rs/lake" ] in
  check
    string
    "the worktree of the same name, before the main checkout"
    "../../fey-rs/lake"
    (found (find_sibling ~checkout:(Filename.concat root "worktrees/fey-data/lake") "fey-rs"))
;;

let a_worktree_without_a_sibling_worktree_falls_back_to_the_main_checkout () =
  let root = layout [ "fey-rs"; "worktrees/fey-data/lake"; "worktrees/fey-rs/other" ] in
  check
    string
    "the main checkout"
    "../../../fey-rs"
    (found (find_sibling ~checkout:(Filename.concat root "worktrees/fey-data/lake") "fey-rs"))
;;

let a_missing_sibling_is_an_error_that_names_the_three_places () =
  let root = layout [ "worktrees/fey-data/lake" ] in
  match find_sibling ~checkout:(Filename.concat root "worktrees/fey-data/lake") "fey-rs" with
  | Ok place -> fail ("found " ^ place)
  | Error message ->
    let message = normalize message in
    List.iter
      (fun place ->
        check bool place true (Str.string_match (Str.regexp (".*" ^ Str.quote place)) message 0))
      [ "../fey-rs"; "../../fey-rs/lake"; "../../../fey-rs" ]
;;

let () =
  run
    "Config Module Tests"
    [ ( "Paths",
        [ test_case "json folder" `Quick test_json_folder;
          test_case "media folder" `Quick test_media_folder;
          test_case
            "entity reference indices file"
            `Quick
            test_entity_reference_indices_file;
          test_case "rust output path" `Quick test_rust_output_path;
          test_case "index next to json" `Quick test_index_next_to_json;
          test_case "json sub folder" `Quick test_json_sub_folder
        ] );
      ( "Siblings",
        [ test_case
            "a_sibling_beside_the_checkout_is_used_as_written"
            `Quick
            a_sibling_beside_the_checkout_is_used_as_written;
          test_case
            "a_worktree_finds_the_sibling_worktree_of_the_same_name"
            `Quick
            a_worktree_finds_the_sibling_worktree_of_the_same_name;
          test_case
            "a_worktree_without_a_sibling_worktree_falls_back_to_the_main_checkout"
            `Quick
            a_worktree_without_a_sibling_worktree_falls_back_to_the_main_checkout;
          test_case
            "a_missing_sibling_is_an_error_that_names_the_three_places"
            `Quick
            a_missing_sibling_is_an_error_that_names_the_three_places
        ] )
    ]
;;
