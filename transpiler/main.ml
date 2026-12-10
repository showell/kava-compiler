(* The transpiler's entry. For one Roc module it reads roc-ast's flat tree
   and roc-types' types, joins them by span, walks the module, and prints
   the refusal report and the module report. When nothing is refused it
   writes the module's OCaml.

     main.exe <module.roc> <module.flat> <app.types> <port folder> <roc-version> <out.ml>

   The port folder holds names.txt, suspicion.txt and fragments.txt.
   scripts/transpile.shale runs the tools and passes their outputs. *)

let usage = "main.exe <module.roc> <module.flat> <app.types> <port folder> <roc-version> <out.ml>"

let run ~roc_path ~flat_path ~types_path ~port_folder ~roc_version ~out_path =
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
  let names = Names.read (Filename.concat port_folder "names.txt") in
  let weights = Translate.read_weights (Filename.concat port_folder "suspicion.txt") in
  let fragments = Emit.read_fragments ~port_folder in
  let source_lines = Array.of_list (Tool_output.read_lines roc_path) in
  let file_name = Filename.basename roc_path in
  let refusals = Refusal.collector () in
  match Reader.roc_module refusals file with
  | None -> Refusal.print_report ~file_name ~source_lines (Refusal.all refusals)
  | Some roc_module ->
    let environment =
      {
        Translate.refusals;
        types = index;
        names;
        module_name = roc_module.module_name;
        record_aliases = Translate.record_aliases roc_module;
        weights;
        loop_depth = 0;
        has_return = false;
        recursion_groups = Module_report.components (Module_report.call_graph roc_module);
      }
    in
    let text = Emit.module_text environment ~roc_name:("js/roc/" ^ file_name) ~fragments roc_module in
    let refused = Refusal.all refusals in
    Refusal.print_report ~file_name ~source_lines refused;
    print_newline ();
    Module_report.print ~file_name ~line_count:(Array.length source_lines) roc_module;
    match text with
    | Some text when refused = [] ->
      Out_channel.with_open_bin out_path (fun channel -> Out_channel.output_string channel text);
      Printf.printf "wrote %s\n" out_path
    | _ ->
      Printf.printf "wrote nothing: %d refusals\n" (List.length refused);
      exit 1

let () =
  match Sys.argv with
  | [| _; roc_path; flat_path; types_path; port_folder; roc_version; out_path |] -> (
    try run ~roc_path ~flat_path ~types_path ~port_folder ~roc_version ~out_path
    with Tool_output.Malformed message ->
      prerr_endline ("transpile: " ^ message);
      exit 1)
  | _ ->
    prerr_endline ("usage: " ^ usage);
    exit 2
