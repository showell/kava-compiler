(* The transpiler's entry. For one Roc module it reads roc-ast's flat tree
   and roc-types' types, joins them by span, walks the module, and prints
   the refusal report and the module report. It writes no OCaml yet.

     main.exe <module.roc> <module.flat> <app.types> <names.txt> <roc-version>

   scripts/transpile.shale runs the tools and passes their outputs. *)

let usage = "main.exe <module.roc> <module.flat> <app.types> <names.txt> <roc-version>"

let run ~roc_path ~flat_path ~types_path ~names_path ~roc_version =
  let tree = Flat_tree.read flat_path in
  let types = Checked_types.read types_path in
  List.iter
    (fun (tool, version) ->
      if version <> roc_version then
        Tool_output.malformed "%s was written by Roc %s, not the pinned %s" tool version roc_version)
    [ ("roc-ast", tree.roc_version); ("roc-types", types.roc_version) ];
  let file =
    match List.filter (fun (f : Flat_tree.file) -> f.path = roc_path) tree.files with
    | [ file ] -> file
    | _ -> Tool_output.malformed "%s holds no single tree for %s" flat_path roc_path
  in
  let records = Checked_types.records_for types roc_path in
  let index = Checked_types.index records in
  let names = Names.read names_path in
  let source_lines = Array.of_list (Tool_output.read_lines roc_path) in
  let file_name = Filename.basename roc_path in
  let refusals = Refusal.collector () in
  match Reader.roc_module refusals file with
  | None -> Refusal.print_report ~file_name ~source_lines (Refusal.all refusals)
  | Some roc_module ->
    let environment = {
        Translate.refusals;
        types = index;
        names;
        module_name = roc_module.module_name;
        record_aliases = Translate.record_aliases roc_module;
      } in
    let translated_types = List.filter_map (Translate.type_declaration environment) roc_module.type_declarations in
    let translated_definitions = List.filter_map (Translate.definition environment) roc_module.definitions in
    Refusal.print_report ~file_name ~source_lines (Refusal.all refusals);
    print_newline ();
    Module_report.print ~file_name ~line_count:(Array.length source_lines) roc_module;
    Printf.printf "translated whole: %d of %d type declarations, %d of %d definitions\n"
      (List.length translated_types) (List.length roc_module.type_declarations)
      (List.length translated_definitions) (List.length roc_module.definitions)

let () =
  match Sys.argv with
  | [| _; roc_path; flat_path; types_path; names_path; roc_version |] -> (
    try run ~roc_path ~flat_path ~types_path ~names_path ~roc_version
    with Tool_output.Malformed message ->
      prerr_endline ("transpile: " ^ message);
      exit 1)
  | _ ->
    prerr_endline ("usage: " ^ usage);
    exit 2
