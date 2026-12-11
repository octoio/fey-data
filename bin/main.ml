let print_errors (dataset : Gamedata.Dataset.dataset) =
  let print_error ({ error; file_path; origin_location } : Gamedata.Dataset.dataset_error)
    =
    match error with
    | None -> ()
    | _ ->
      Gamedata.Io.print_warning @@ Printf.sprintf "Origin: %s" origin_location;
      Gamedata.Io.print_warning @@ Printf.sprintf "File: %s" file_path;
      Gamedata.Validate.print_validation_error error
  in
  List.iter print_error dataset.errors
;;

let write_entity_index (dataset : Gamedata.Dataset.dataset) =
  Gamedata.Io.print_info "Generating entity reference indices...";
  Gamedata.Io.write_file
    Config.Constants.entity_reference_indices_file
    (Data.Entity_j.string_of_entity_index_container dataset.entity_index_container);
  Gamedata.Io.print_success "Entity reference indices generated successfully."
;;

let get_all_atd_files () =
  Gamedata.Io.find_all_files_in_directory
    (fun file -> Filename.check_suffix file ".atd")
    "lib"
  |> List.map (fun file ->
    Gamedata.Io.print_info @@ Printf.sprintf "Found ATD file: %s" file;
    file)
;;

let parse_atd_modules atd_files =
  List.map (fun file -> (file, snd (Rust.Utils.parse_atd_file file))) atd_files
;;

(* The entity files are all documents of the root type of entity.atd *)
let coverage_root = ("entity", "entity_definition_internal")

(* Roots whose documents are not entity files, so they only count as reaching their types: the
   portrait metadata is a pipeline output (read by bin/portraitcheck.ml), the entity index is
   what [write_entity_index] writes *)
let other_roots = [ ("portrait", "portrait_meta"); ("entity", "entity_index_container") ]

let entity_documents () =
  Gamedata.Io.find_all_files_in_directory
    (fun file -> Filename.check_suffix file ".json")
    Config.Constants.json_folder
  |> List.map Yojson.Safe.from_file
;;

let check_schema_coverage modules documents =
  Gamedata.Io.print_info "Checking schema coverage...";
  let allowlist =
    Rust.Coverage.parse_allowlist
      (Gamedata.Io.read_file Config.Constants.coverage_allowlist_file)
  in
  match
    Rust.Coverage.check
      ~allowlist_file:Config.Constants.coverage_allowlist_file
      ~root:coverage_root
      ~other_roots
      ~modules
      ~documents
      ~allowlist
      ()
  with
  | [] -> Gamedata.Io.print_success "Schema coverage holds."
  | problems ->
    List.iter Gamedata.Io.print_warning problems;
    exit 1
;;

(* The fields only the fey-assets pipeline reads (its `pipeline/data-reads.txt`) must still be in
   the schema and set by the data; a missing file is an error, an empty one is fine *)
let check_pipeline_reads modules documents =
  let file = Config.Constants.pipeline_reads_file in
  Gamedata.Io.print_info "Checking the pipeline reads...";
  if not (Sys.file_exists file)
  then (
    Gamedata.Io.print_error
      (Printf.sprintf "No pipeline reads list at %s (fey-assets pipeline/data-reads.txt)" file);
    exit 1);
  match Rust.Coverage.parse_pipeline_reads ~reads_file:file (Gamedata.Io.read_file file) with
  | Error problems ->
    List.iter Gamedata.Io.print_warning problems;
    exit 1
  | Ok rows ->
    (match
       Rust.Coverage.check_pipeline_reads ~reads_file:file ~root:coverage_root ~modules ~documents rows
     with
     | [] ->
       Gamedata.Io.print_success
         (Printf.sprintf "pipeline reads: %d rows, all in the schema" (List.length rows))
     | problems ->
       List.iter Gamedata.Io.print_warning problems;
       exit 1)
;;

(* Last, once validation, coverage and the index passed: the json folder's stamp *)
let write_data_stamp () =
  Gamedata.Io.write_file
    Config.Constants.data_stamp_file
    (Gamedata.Data_stamp.of_directory Config.Constants.json_folder ^ "\n");
  Gamedata.Io.print_success "Data stamp written."
;;

let generate_rust_types modules =
  Gamedata.Io.print_info "Generating Rust files...";
  Rust.Main.generate_rust modules
  |> Rust.Output.write_rs_files Config.Constants.rust_output_path
  |> ignore;
  Gamedata.Io.print_success "Rust files written."
;;

(* Which checkout each sibling repo resolved to (fey-data.config, Config.Constants.siblings), so
   nobody validates or writes into the wrong tree unknowingly; a missing one stops the run *)
let report_siblings () =
  List.iter
    (fun (repo, found) ->
      match found with
      | Ok place -> Gamedata.Io.print_info @@ Printf.sprintf "Sibling %s: %s" repo place
      | Error message ->
        Gamedata.Io.print_error message;
        exit 1)
    Config.Constants.siblings
;;

let () =
  (* watch.fish asks where the entity JSON is, resolved like every other path *)
  if Array.exists (String.equal "--json-folder") Sys.argv
  then (
    print_endline Config.Constants.json_folder;
    exit 0);
  report_siblings ();
  Gamedata.Io.print_info "Starting validation...";
  match Gamedata.Processing.generate_dataset Config.Constants.json_folder with
  | Error dataset ->
    print_errors dataset;
    exit 1
  | Ok dataset ->
    Gamedata.Io.print_success "Validation successful";
    Gamedata.Io.print_info "Reading ATD files...";
    let modules = parse_atd_modules (get_all_atd_files ()) in
    let documents = entity_documents () in
    check_schema_coverage modules documents;
    check_pipeline_reads modules documents;
    write_entity_index dataset;
    generate_rust_types modules;
    write_data_stamp ();
    Gamedata.Io.print_success "Process completed successfully."
;;
