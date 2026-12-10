(* The transpiler's entry. For one Roc module it reads roc-ast's flat tree
   and roc-types' types, joins them by span, walks the module, and prints
   the refusal report and the module report. When nothing is refused it
   writes the module's OCaml.

     main.exe <module.roc> <module.flat> <app.types> <port folder> <roc-version> <out.ml>

   The port folder holds names.txt, suspicion.txt and fragments.txt.
   scripts/transpile.shale runs the tools and passes their outputs. *)

let usage = "main.exe <module.roc | equality> <module.flat> <app.types> <port folder> <roc-version> <out.ml>"

let run ~roc_path ~flat_path ~types_path ~port_folder ~roc_version ~out_path =
  let tree = Flat_tree.read flat_path in
  let types = Checked_types.read types_path in
  List.iter
    (fun (tool, version) ->
      if version <> roc_version then
        Tool_output.malformed "%s was written by Roc %s, not the pinned %s" tool version roc_version)
    [ ("roc-ast", tree.roc_version); ("roc-types", types.roc_version) ];
  let names = Names.read (Filename.concat port_folder "names.txt") in
  let weights = Translate.read_weights (Filename.concat port_folder "suspicion.txt") in
  let fragments = Emit.read_fragments ~port_folder in
  (* Every module of the run, read (their own refusals are reported when each
     is the target), for the reachability graph and the declared types. *)
  let layer =
    List.filter_map
      (fun (f : Flat_tree.file) ->
        Option.map
          (fun m -> (f.path, { Reachability.roc_module = m; index = Checked_types.index (Checked_types.records_for types f.path) }))
          (Reader.roc_module (Refusal.collector ()) f))
      tree.files
  in
  let entries = Reachability.read_entry_points (Filename.concat port_folder "entry_points.txt") in
  let is_reachable = Reachability.reachable (List.map snd layer) entries in
  let equality_declared =
    Equality.declared_types
      (List.map (fun (_, l) -> fst (Anonymous_types.name_types names l.Reachability.roc_module)) layer)
  in
  (* The modules past their cutover (compiler/), read from its files' first lines. *)
  let cut_over =
    let folder = Filename.concat (Filename.dirname port_folder) "compiler" in
    if not (Sys.file_exists folder) then []
    else
      Sys.readdir folder |> Array.to_list |> List.sort compare
      |> List.filter_map (fun f ->
             if not (Filename.check_suffix f ".ml") then None
             else
               let text = In_channel.with_open_bin (Filename.concat folder f) In_channel.input_all in
               match String.index_opt text '\n' with
               | None -> None
               | Some _ -> (
                 let marker = "js/roc/" in
                 let rec find i = if i + String.length marker > String.length text then None else if String.sub text i (String.length marker) = marker then Some i else find (i + 1) in
                 match find 0 with
                 | Some i -> (
                   let start = i + String.length marker in
                   match String.index_from_opt text start '.' with Some stop -> Some (String.sub text start (stop - start)) | None -> None)
                 | None -> None))
  in
  (* One module's translation: its text, its refusals, its environment. *)
  let translate ?derived ~roc_path ~refusals () =
    let file =
      match List.filter (fun (f : Flat_tree.file) -> f.path = roc_path) tree.files with
      | [ file ] -> file
      | _ -> Tool_output.malformed "%s holds no single tree for %s" flat_path roc_path
    in
    let index = Checked_types.index (Checked_types.records_for types roc_path) in
    match Reader.roc_module refusals file with
    | None -> None
    | Some whole_module ->
    let layer = List.map (fun (path, l) -> if path = roc_path then { Reachability.roc_module = whole_module; index } else l) layer in
    let reached, unreachable =
      List.partition (fun (d : Syntax.definition) -> is_reachable whole_module.module_name d.definition_name)
        whole_module.definitions
    in
    (* The unions the run's other modules declare or name, so one shape gets one type. *)
    let known =
      List.filter_map
        (fun (d : Equality.declared) ->
          match d.declaration.definition.shape with
          | Syntax.Type_tag_union tags when d.module_name <> whole_module.module_name ->
            Some (d.qualified, List.sort compare (List.map (fun (t : Syntax.tag_type) -> t.tag_name) tags))
          | _ -> None)
        equality_declared
    in
    let roc_module, named = Anonymous_types.name_types ~known names { whole_module with definitions = reached } in
    (* Local anonymous records, named by place (local_records.ml). *)
    let local_records =
      Local_records.name_types names ~types:index ~declared:equality_declared
        ~known_shapes:
          (List.map snd (Translate.record_aliases roc_module)
          @ List.concat_map
              (fun (l : Reachability.layer_module) ->
                if l.roc_module.module_name = roc_module.module_name then [] else List.map snd (Translate.record_aliases l.roc_module))
              layer)
        ~pairs:(Translate.read_pairs (Filename.concat port_folder "pairs.txt"))
        roc_module
    in
    let roc_module = { roc_module with type_declarations = roc_module.type_declarations @ local_records } in
    let named = named @ local_records in
    List.iter
      (fun (d : Syntax.type_declaration) ->
        Printf.printf "named type: %s, %s\n" d.type_name (Option.value d.named_for ~default:""))
      named;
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
        imported_aliases =
          List.concat_map
            (fun (l : Reachability.layer_module) ->
              if l.roc_module.module_name = roc_module.module_name then []
              else
                List.map (fun (alias, fields) -> (l.roc_module.module_name ^ "." ^ alias, fields)) (Translate.record_aliases l.roc_module))
            layer;
        calls_to =
          (let calls = Hashtbl.create 64 in
           List.iter
             (fun (l : Reachability.layer_module) ->
               List.iter
                 (fun (d : Syntax.definition) ->
                   if is_reachable l.roc_module.module_name d.definition_name then
                     List.iter
                       (fun (e : Syntax.expression) ->
                         match e.shape with
                         | Syntax.Call { callee = { shape = Syntax.Variable n; _ }; arguments } -> (
                           let own =
                             match Module_report.own_name roc_module.module_name n with
                             | Some f -> Some f
                             | None when n.qualifier = None && l.roc_module.module_name = roc_module.module_name -> Some n.base
                             | None -> None
                           in
                           match own with
                           | Some f -> Hashtbl.replace calls f (arguments :: Option.value (Hashtbl.find_opt calls f) ~default:[])
                           | None -> ())
                         | _ -> ())
                       (Reachability.subexpressions d.definition_value))
                 l.roc_module.definitions)
             layer;
           Hashtbl.fold (fun f args acc -> (f, args) :: acc) calls []);
        declared_unions =
          List.concat_map
            (fun (l : Reachability.layer_module) ->
              List.filter_map
                (fun (d : Syntax.type_declaration) ->
                  match d.definition.shape with
                  | Syntax.Type_tag_union tags ->
                    Some
                      ( l.roc_module.module_name ^ "." ^ d.type_name,
                        List.sort compare (List.map (fun (t : Syntax.tag_type) -> t.tag_name) tags) )
                  | _ -> None)
                (if l.roc_module.module_name = roc_module.module_name then roc_module.type_declarations
                 else
                   (* the other modules' declarations with their named anonymous types *)
                   List.filter_map
                     (fun (d : Equality.declared) ->
                       if d.module_name = l.roc_module.module_name then Some d.declaration else None)
                     equality_declared))
            layer;
        is_printer =
          List.mem roc_module.module_name
            (List.filter (fun l -> l <> "" && l.[0] <> '#') (List.map String.trim (Tool_output.read_lines (Filename.concat port_folder "printers.txt"))));
        alias_parameters =
          List.map (fun (d : Syntax.type_declaration) -> (d.type_name, List.length d.type_parameters)) roc_module.type_declarations;
        pairs = Translate.read_pairs (Filename.concat port_folder "pairs.txt");
        var_modes = [];
        try_names = [];
        uses_let_star = false;
        loop_count = 0;
        annotation_types = [];
        var_renames = [];
        parameter_types = [];
        cut_over;
        equality_declared = equality_declared @ Equality.declared_types [ { roc_module with type_declarations = local_records } ];
        equality_wanted = [];
      }
    in
    let text = Emit.module_text ?derived environment ~roc_name:("js/roc/" ^ Filename.basename roc_path) ~fragments roc_module in
    Some (whole_module, reached, unreachable, environment, text)
  in
  (* The derived equalities the whole run needs: what every module compares,
     and what their parts need. *)
  let needed_equalities () =
    let roots =
      List.concat_map
        (fun (path, _) ->
          match translate ~roc_path:path ~refusals:(Refusal.collector ()) () with
          | Some (_, _, _, environment, _) -> environment.Translate.equality_wanted
          | None -> [])
        layer
    in
    Equality.closure names equality_declared (List.fold_left (fun acc q -> if List.mem q acc then acc else acc @ [ q ]) [] roots)
  in
  if roc_path = "equality" then begin
    (* The equality run: the needed equalities of the modules past their cutover. *)
    match Equality.functions_text ~cut_over ~from:"equality" names equality_declared (needed_equalities ()) with
    | None -> Printf.printf "equality: no derived equality is needed outside the generated modules\n"
    | Some text ->
      let text =
        "(* Generated by the transpiler (transpiler/equality.ml): Roc's derived\n   equality for the compared types of modules past their cutover. Never\n   edited by hand. *)\n\nopen Roc\n\n" ^ text ^ "\n"
      in
      Out_channel.with_open_bin out_path (fun channel -> Out_channel.output_string channel text);
      Printf.printf "equality: %s\n" out_path
  end
  else
  let source_lines = Array.of_list (Tool_output.read_lines roc_path) in
  let file_name = Filename.basename roc_path in
  let refusals = Refusal.collector () in
  let derived =
    let target_module =
      match List.assoc_opt roc_path layer with Some l -> l.Reachability.roc_module.module_name | None -> ""
    in
    Equality.functions_text ~cut_over ~from:target_module names equality_declared (needed_equalities ())
  in
  match translate ?derived ~roc_path ~refusals () with
  | None ->
    Refusal.print_report ~file_name ~source_lines (Refusal.all refusals);
    exit 1
  | Some (whole_module, reached, unreachable, environment, text) ->
    ignore environment;
    (* The reader read the whole module; a refusal inside an unreachable
       definition is not this layer's. *)
    let inside (span : Span.t) (outer : Span.t) =
      compare (outer.start.line, outer.start.column) (span.start.line, span.start.column) <= 0
      && compare (span.stop.line, span.stop.column) (outer.stop.line, outer.stop.column) <= 0
    in
    let in_unreachable (r : Refusal.t) =
      match r.span with
      | None -> false
      | Some span ->
        List.exists
          (fun (d : Syntax.definition) -> match d.definition_span with Some outer -> inside span outer | None -> false)
          unreachable
    in
    let refused = List.filter (fun r -> not (in_unreachable r)) (Refusal.all refusals) in
    Refusal.print_report ~file_name ~source_lines refused;
    print_newline ();
    Module_report.print ~file_name ~line_count:(Array.length source_lines) whole_module;
    Printf.printf "reachable from port/entry_points.txt: %d definitions; unreachable, not translated: %d%s\n"
      (List.length reached) (List.length unreachable)
      (if unreachable = [] then ""
       else " (" ^ String.concat ", " (List.map (fun (d : Syntax.definition) -> d.definition_name) unreachable) ^ ")");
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
