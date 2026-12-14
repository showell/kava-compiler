(* The transpiler's entry: one run over the modules of a layer. It reads
   roc-ast's flat tree (every module of the run) and roc-types' types, finds
   what the entry points reach, names the anonymous types once for the run,
   collects the derived equalities the run needs, then translates each
   target module and writes it when nothing is refused (and equality.ml
   for the modules past their cutover, when they need one).

     main.exe <run.flat> <app.types> <port folder> <hand folder> <roc-version> <out folder> <cut-over modules> <targets>

   <hand folder> holds the cut-over modules' hand OCaml the run's output is
   built with (front_end/, or transpile.shale's `context=`): where the names
   a cut-over module must still declare are looked for.

   <cut-over modules> and <targets> are comma lists of Roc module names
   (`Lexer`; `NumberText,Ast,...`); the cut-over ones are context, never
   written. scripts/transpile.shale runs the tools and passes their outputs.

   Its output is unchecked: main.exe refuses no name capture (docs/PLAN.md,
   "Checking the emitted OCaml"). Only scripts/transpile.shale's names check
   holds the .ml it writes to its .names table, so any other caller must
   run that check (transpiler/checks/check_names.exe on the build's .cmt files) before
   trusting the text. *)

let usage = "main.exe <run.flat> <app.types> <port folder> <hand folder> <roc-version> <out folder> <cut-over modules> <targets>"

let words list = List.filter (fun w -> w <> "") (String.split_on_char ',' list)

(* A module's .ml, its names' sentinels replaced by their spellings, and
   beside it the table of what each name stands for (Provenance): parser.ml
   and parser.names. *)
let write_with_names out_path text =
  let text, entries = Provenance.splice_names text in
  Out_channel.with_open_bin out_path (fun channel -> Out_channel.output_string channel text);
  Out_channel.with_open_bin (Filename.remove_extension out_path ^ ".names") (fun channel ->
      Out_channel.output_string channel (Provenance.table_text entries))

let run ~flat_path ~types_path ~port_folder ~hand_folder ~roc_version ~out_folder ~cut_over ~targets =
  Provenance.start_recording ();
  let tree = Flat_tree.read flat_path in
  let types = Checked_types.read types_path in
  (* Roc's Can's bindings (roc-types format 2), which every definition's
     walk is held to; a format-1 file has none, and the run says so. *)
  let roc_can = Can_bindings.read types_path in
  print_endline
    (match roc_can with
     | Absent why -> Can_bindings.skipped_line why
     | Held _ -> "can check: on: every read the walk resolves is held to Roc's Can (roc-types format 2)");
  List.iter
    (fun (tool, version) ->
      if version <> roc_version then
        Tool_output.malformed "%s was written by Roc %s, not the pinned %s" tool version roc_version)
    [ ("roc-ast", tree.roc_version); ("roc-types", types.roc_version) ];
  let names = { (Names.read (Filename.concat port_folder "names.txt")) with modules = Names.read_module_names (Filename.concat port_folder "module_names.txt") } in
  let weights = Translate.read_weights (Filename.concat port_folder "suspicion.txt") in
  let fragments = Emit.read_fragments ~port_folder in
  let pairs = Translate.read_pairs (Filename.concat port_folder "pairs.txt") in
  let shapes = Cut_over_shapes.read (Filename.concat port_folder "cut_over_shapes.txt") in
  let printers =
    List.filter (fun l -> l <> "" && l.[0] <> '#') (List.map String.trim (Tool_output.read_lines (Filename.concat port_folder "printers.txt")))
  in
  (* Every module of the run, read once; each keeps its reader's refusals.
     Its types, written and checked, are the cut-over layers' from here on. *)
  let as_read =
    List.filter_map
      (fun (f : Flat_tree.file) ->
        let refusals = Refusal.collector () in
        let source = Array.of_list (Tool_output.read_lines f.path) in
        Option.map (fun m -> (f, m, refusals)) (Reader.roc_module refusals ~source f))
      tree.files
  in
  (* Each module's Can bindings with its top-level definitions, by name. *)
  let roc_can_scopes = Hashtbl.create 16 in
  (match roc_can with
   | Absent _ -> ()
   | Held modules ->
     List.iter
       (fun ((f : Flat_tree.file), (m : Syntax.roc_module), _) ->
         let last_part name = match String.rindex_opt name '.' with Some at -> String.sub name (at + 1) (String.length name - at - 1) | None -> name in
         Hashtbl.replace roc_can_scopes m.module_name
           {
             Can_bindings.bindings = Can_bindings.for_module modules f.path;
             top_level = List.filter_map (fun (d : Syntax.definition) -> Option.map (fun s -> (last_part d.definition_name, s)) d.definition_span) m.definitions;
           })
       as_read);
  (* Every Roc module of the source tree: each `.roc` file in a folder the
     run's files are in (js/roc, kava/roc), by its module name. *)
  let source_modules =
    List.concat_map
      (fun folder ->
        List.filter_map
          (fun file -> if Filename.check_suffix file ".roc" then Some (Filename.chop_suffix file ".roc") else None)
          (Array.to_list (Sys.readdir folder)))
      (List.sort_uniq compare (List.map (fun (f : Flat_tree.file) -> Filename.dirname f.path) tree.files))
  in
  (* A module written as another Roc module's own name would meet it: stop. *)
  (match Names.module_names_taken names ~source_modules with
   | [] -> ()
   | taken -> Tool_output.malformed "port/module_names.txt: OCaml modules that are a Roc module's own name: %s" (String.concat ", " (List.map (fun (roc, ocaml) -> roc ^ " " ^ ocaml) taken)));
  (* A table line that names no declared type or field is a no-op: stop. *)
  (match
     Cut_over_shapes.unused shapes ~source_modules
       ~modules:(List.map (fun (_, (m : Syntax.roc_module), _) -> m.module_name) as_read)
       ~declared:
         (List.concat_map
            (fun (_, (m : Syntax.roc_module), _) ->
              List.map
                (fun (d : Syntax.type_declaration) ->
                  ( m.module_name ^ "." ^ d.type_name,
                    match d.definition.shape with Syntax.Type_record fields -> List.map (fun (r : Syntax.record_field_type) -> r.field_name) fields | _ -> [] ))
                m.type_declarations)
            as_read)
   with
   | [] -> ()
   | unused -> Tool_output.malformed "port/cut_over_shapes.txt: lines that name no declared type or field: %s" (String.concat "; " unused));
  let read =
    List.map
      (fun ((f : Flat_tree.file), m, refusals) ->
        ( f.path,
          Cut_over_shapes.roc_module shapes m,
          refusals,
          (let own = List.map (fun (d : Syntax.type_declaration) -> d.type_name) (m : Syntax.roc_module).type_declarations in
           let converted t = Cut_over_shapes.checked shapes (Checked_type.qualified_own ~module_name:m.module_name ~own t) in
           Checked_types.index ~converted (Checked_types.records_for types f.path)) ))
      as_read
  in
  let module_names = List.map (fun (_, (m : Syntax.roc_module), _, _) -> m.module_name) read in
  List.iter
    (fun m -> if not (List.mem m module_names) then Tool_output.malformed "the run holds no module %s" m)
    (cut_over @ targets);
  let layer = List.map (fun (_, m, _, index) -> { Reachability.roc_module = m; index }) read in
  let entries = Reachability.read_entry_points (Filename.concat port_folder "entry_points.txt") in
  let is_reachable = Reachability.reachable layer entries in
  (* The anonymous types, named once for the run, in the run's order: a
     shape the run already declares or named is that type (one owner per
     shape); a module's local records come after its annotations' types. *)
  let visible = Equality.visible_to in
  (* First every module's declared and annotated types (their anonymous
     unions and records), then every module's local records, so a local
     shape finds a type some module declares before naming its own. The
     duplicate unions (duplicate_unions.ml) merge in the run's order, each
     module's before it names its own anonymous types. *)
  let merged, merges =
    Duplicate_unions.merge_run ~cut_over
      (List.map (fun (_, m, _, index) -> (m, index)) read)
      ~name_own:(fun ~declared (whole : Syntax.roc_module) ->
        let reached, unreachable =
          List.partition (fun (d : Syntax.definition) -> is_reachable whole.module_name d.definition_name) whole.definitions
        in
        (* A module names only its own types and those of modules it imports:
           ownership follows the import order, so no module comes to depend
           on one that depends on it. Its local records (below) also see the
           owners of the merged unions it imports, which are earlier in the
           run, so they make no cycle either. *)
        let named_module, named, ambiguous =
          Anonymous_types.name_types ~declared:(visible whole declared) names { whole with definitions = reached }
        in
        ( (named_module, named, ambiguous, reached, unreachable),
          Equality.declared_types [ { named_module with type_declarations = named } ] ))
  in
  List.iter
    (fun (m : Duplicate_unions.merge) -> Printf.printf "merged union: %s is %s (the same tags and payload types, named earlier in the run)\n" m.merged m.owner)
    merges;
  let annotated =
    List.map2
      (fun (path, _, refusals, index) (whole, (named_module, named, ambiguous, reached, unreachable)) ->
        (path, whole, named_module, named, ambiguous, reached, unreachable, refusals, index))
      read merged
  in
  (* The modules [name] sees (imports.ml), the imports as merged (the
     payload records below add none). *)
  let merged_imports_of n =
    match List.find_opt (fun (_, _, (m : Syntax.roc_module), _, _, _, _, _, _) -> m.module_name = n) annotated with
    | Some (_, _, m, _, _, _, _, _, _) -> m.imports
    | None -> []
  in
  let seen_by name = Imports.seen_by ~imports_of:merged_imports_of name in
  (* Payload records (payload_records.ml): a tag's record payload that
     reached code holds whole gets a record type of its own, before the
     local records are named, so a local record of its shape is it
     (KavaOwnershipWalk's `{ callee, arguments, at }` is Ast's Call
     payload once Compile holds that payload whole). *)
  let annotated =
    let rewritten, payloads =
      Payload_records.name names ~cut_over ~seen_by
        ~declared:(Equality.declared_types (List.map (fun (_, _, named_module, _, _, _, _, _, _) -> named_module) annotated))
        (List.map (fun (_, _, named_module, _, _, reached, _, _, index) -> (named_module, index, reached)) annotated)
    in
    List.iter
      (fun ((h : Payload_records.held), q) -> Printf.printf "payload record: %s's %s holds a %s (code holds its payload whole)\n" h.union h.tag q)
      payloads;
    List.map2
      (fun (path, whole, _, named, ambiguous, reached, unreachable, refusals, index) named_module ->
        (path, whole, named_module, named, ambiguous, reached, unreachable, refusals, index))
      annotated rewritten
  in
  (* The declared list again, each module's fields now naming their unions. *)
  let declared_so_far = ref (Equality.declared_types (List.map (fun (_, _, named_module, _, _, _, _, _, _) -> named_module) annotated)) in
  (* The types the local records named (qualified), for the second merge below. *)
  let local_types = ref [] in
  let prepared =
    List.map
      (fun (path, whole, (named_module : Syntax.roc_module), named, ambiguous, reached, unreachable, refusals, index) ->
        let own_aliases m = List.map snd (Translate.record_aliases m) in
        let local_records =
          Local_records.name_types names ~types:index ~declared:(Duplicate_unions.visible_with_owners merges named_module !declared_so_far)
            ~known_shapes:
              (* Every module's records as named so far: declared, and named
                 from fields and annotations (KavaState's
                 `parameter_holds_holds`, which KavaReaderFunctions builds). *)
              (own_aliases named_module
              @ List.concat_map
                  (fun (_, _, (m : Syntax.roc_module), _, _, _, _, _, _) ->
                    if m.module_name = named_module.module_name || not (List.mem m.module_name (seen_by named_module.module_name)) then []
                    else own_aliases m)
                  annotated)
            ~pairs named_module
        in
        let named_here = Equality.declared_types [ { named_module with type_declarations = local_records } ] in
        declared_so_far := !declared_so_far @ named_here;
        local_types := !local_types @ List.map (fun (d : Equality.declared) -> d.qualified) named_here;
        let final = { named_module with type_declarations = named_module.type_declarations @ local_records } in
        (path, whole, final, named @ local_records, ambiguous, reached, unreachable, refusals, index))
      annotated
  in
  (* The duplicate unions again, now that the local records named theirs:
     a union a module's code builds is named after every module's
     annotations (above), so an earlier module's local union
     (Inspect.properties_in_key_order's `[After, Before, Same]`) and a later
     module's annotated one of the same shape (ValueRules.ordering_of_text's)
     were both named, and Equality.resolve found two owners for the shape.
     The same rule as the first merge (duplicate_unions.ml), run on the
     declarations as they now stand, making only the merges with a local
     union on either side: two annotations' twins the first merge left
     (a module's annotation is named after its merge) stay as they were. *)
  let prepared =
    let merged, local_merges =
      Duplicate_unions.merge_run ~cut_over ~owners_seen_only:true
        ~is_allowed:(fun (m : Duplicate_unions.merge) -> List.mem m.merged !local_types || List.mem m.owner !local_types)
        ~name_own:(fun ~declared:_ _ -> ((), []))
        (List.map (fun (_, _, final, _, _, _, _, _, index) -> (final, index)) prepared)
    in
    List.iter
      (fun (m : Duplicate_unions.merge) -> Printf.printf "merged union: %s is %s (the same tags and payload types, named earlier in the run)\n" m.merged m.owner)
      local_merges;
    let is_merged (m : Syntax.roc_module) (d : Syntax.type_declaration) =
      List.exists (fun (x : Duplicate_unions.merge) -> x.merged = m.module_name ^ "." ^ d.type_name) local_merges
    in
    List.map2
      (fun (path, whole, (final : Syntax.roc_module), named, ambiguous, reached, unreachable, refusals, index) ((merged_final : Syntax.roc_module), ()) ->
        (path, whole, merged_final, List.filter (fun d -> not (is_merged final d)) named, ambiguous, reached, unreachable, refusals, index))
      prepared merged
  in
  (* A module whose imports reach past the run, naming a twin of a type it
     can't see (Imports.twins_past_the_run): stop, saying why. *)
  (let finals = List.map (fun (_, _, (final : Syntax.roc_module), _, _, _, _, _, _) -> final) prepared in
   let imports_of n = match List.find_opt (fun (f : Syntax.roc_module) -> f.module_name = n) finals with Some f -> f.imports | None -> [] in
   let in_run n = List.exists (fun (f : Syntax.roc_module) -> f.module_name = n) finals in
   let declared = Equality.declared_types finals in
   match
     List.concat_map
       (fun (_, _, (final : Syntax.roc_module), named, _, _, _, _, _) ->
         if List.mem final.module_name cut_over then [] else Imports.twins_past_the_run ~in_run ~imports_of ~declared final named)
       prepared
   with
   | [] -> ()
   | twins -> Tool_output.malformed "types named past the run's imports:\n  %s" (String.concat "\n  " twins));
  (* Pass 3's dead-tag step (dead_tags.ml): a tag no code of the run builds
     leaves its union, its match arms and the checked types, before anything
     reads the declarations. From here on `prepared` holds the pruned trees;
     `read`, `layer` and each entry's `whole` and `named` keep the unpruned
     ones, read only for names, spans, reachability and calls_to's
     record-literal shapes, never emitted from. *)
  let prepared, dead_tags =
    let pruned, dead_tags =
      Dead_tags.remove ~cut_over ~entries
        ~modules:(List.map (fun (_, _, final, _, _, reached, _, _, index) -> (final, index, reached)) prepared)
    in
    ( List.map2
        (fun (path, whole, _, named, ambiguous, _, unreachable, refusals, _) (final, index, reached) ->
          (path, whole, final, named, ambiguous, reached, unreachable, refusals, index))
        prepared pruned,
      dead_tags )
  in
  (* A type the run names in a cut-over module that generated code can name
     must still be declared by that module's hand-owned OCaml, under the name
     names.txt gives it (Cut_over_shapes.nameable_types says which: those the
     targets' types and annotations reach, and the annotations of the
     cut-over functions they call). *)
  let nameable =
    let final_of name =
      List.find_map (fun (_, _, (final : Syntax.roc_module), _, _, _, _, _, _) -> if final.module_name = name then Some final else None) prepared
    in
    let declaration_of qualified =
      let m = Cut_over_shapes.module_of qualified in
      let base = String.sub qualified (String.length m + 1) (String.length qualified - String.length m - 1) in
      Option.bind (final_of m) (fun (final : Syntax.roc_module) ->
          List.find_map
            (fun (d : Syntax.type_declaration) -> if d.type_name = base then Some (m, d.definition) else None)
            final.type_declarations)
    in
    let annotation_of (module_name, name) =
      Option.bind (final_of module_name) (fun (final : Syntax.roc_module) ->
          List.find_map
            (fun (d : Syntax.definition) -> if d.definition_name = name then Option.map (fun a -> (module_name, a)) d.annotation else None)
            final.definitions)
    in
    let roots =
      List.concat_map
        (fun (l : Reachability.layer_module) ->
          if not (List.mem l.roc_module.module_name targets) then []
          else
            match final_of l.roc_module.module_name with
            | None -> []
            | Some final ->
              List.map (fun (d : Syntax.type_declaration) -> (final.module_name, d.definition)) final.type_declarations
              @ List.filter_map (fun (d : Syntax.definition) -> Option.map (fun a -> (final.module_name, a)) d.annotation) final.definitions
              @ List.filter_map annotation_of
                  (List.concat_map
                     (fun (d : Syntax.definition) ->
                       if is_reachable l.roc_module.module_name d.definition_name then
                         List.filter (fun (m, _) -> List.mem m cut_over) (Reachability.edges layer l d)
                       else [])
                     l.roc_module.definitions))
        layer
    in
    Cut_over_shapes.nameable_types ~declaration_of roots
  in
  let undeclared =
    List.concat_map
      (fun (_, (whole : Syntax.roc_module), _, named, _, _, _, _, _) ->
        (* An option in the hand code (port/cut_over_shapes.txt) is no declared type. *)
        let to_check =
          List.filter
            (fun (d : Syntax.type_declaration) ->
              let qualified = whole.module_name ^ "." ^ d.type_name in
              List.mem qualified nameable && not (List.mem qualified shapes.Cut_over_shapes.option_unions))
            named
        in
        if not (List.mem whole.module_name cut_over) || to_check = [] then []
        else if List.mem_assoc whole.module_name names.Names.modules then
          (* A cut-over module read as another OCaml module (port/module_names.txt) has no hand file of its own name to hold its types. *)
          Tool_output.malformed "%s is read as %s (port/module_names.txt), so generated code can't name its types: %s" whole.module_name
            (Names.ocaml_module names whole.module_name)
            (String.concat ", " (List.map (fun (d : Syntax.type_declaration) -> d.type_name) to_check))
        else begin
          let path = Filename.concat hand_folder (Names.snake_case whole.module_name ^ ".ml") in
          if not (Sys.file_exists path) then Tool_output.malformed "%s is a cut-over module with no %s" whole.module_name path;
          let text = In_channel.with_open_bin path In_channel.input_all in
          List.filter_map
            (fun (d : Syntax.type_declaration) ->
              let ocaml = Names.type_name names d.type_name in
              if Cut_over_shapes.declares_type text ocaml then None
              else
                Some
                  (Printf.sprintf "%s.%s (named for %s) is named %s, which %s does not declare" whole.module_name d.type_name
                     (Option.value d.named_for ~default:"a place") ocaml path))
            to_check
        end)
      prepared
  in
  if undeclared <> [] then
    Tool_output.malformed "types the run names in cut-over modules that their hand OCaml no longer declares (rename each there, or give port/names.txt its new name):\n  %s"
      (String.concat "\n  " undeclared);
  (* The run's declared types, each anonymous one named: one list everywhere. *)
  let declared =
    Equality.declared_types
      (List.map (fun (_, _, (final : Syntax.roc_module), _, _, _, _, _, _) -> final) prepared)
  in
  let finals = List.map (fun (_, _, final, _, _, _, _, _, _) -> final) prepared in
  let final_imports_of name =
    match List.find_opt (fun (f : Syntax.roc_module) -> f.module_name = name) finals with Some f -> f.imports | None -> []
  in
  (* The declared types translation may choose among (a tag's union, a
     record literal's type): a type named inside a cut-over module's own
     code, which no generated code can name (Parser.label_name, met through
     Parser.program_of), is none of them. *)
  let nameable_declared =
    List.filter (fun (d : Equality.declared) -> Cut_over_shapes.is_nameable ~cut_over ~nameable d.module_name d.qualified) declared
  in
  (* Generalized local lambdas (generalized_lambdas.ml): typed from their
     reads, into each module's checked types, before anything translates;
     then each annotated definition's open unions closed by its annotation
     (annotated_unions.ml). *)
  List.iter
    (fun (_, _, (final : Syntax.roc_module), _, _, _, _, refusals, index) ->
      Generalized_lambdas.retype ~index ~declared refusals final.definitions;
      Annotated_unions.close ~module_name:final.module_name ~index ~declared final.definitions)
    prepared;
  (* The string builders (string_builders.ml): decided for the run, first
     before the run's compared types are known, then again with them. *)
  let builders_for compared =
    String_builders.decide ~declared
      ~definitions:
        (List.concat_map
           (fun (_, (whole : Syntax.roc_module), _, _, _, reached, _, _, _) -> List.map (fun d -> (whole.module_name, d)) reached)
           prepared)
      ~cut_over ~shapes ~pairs ~compared
  in
  let builders = builders_for [] in
  (* The record parameters that are labelled arguments (named_arguments.ml),
     decided once for the run. *)
  let named_arguments =
    Named_arguments.decide ~cut_over ~entries ~pairs
      ~definitions:
        (List.concat_map
           (fun (_, (whole : Syntax.roc_module), _, _, _, reached, _, _, _) -> List.map (fun d -> (whole.module_name, d)) reached)
           prepared)
  in
  (* The unions that are options (options.ml): decided for the run, first
     before the run's compared types are known, then again with them. *)
  let options_for compared =
    Options.decide ~cut_over_options:shapes.Cut_over_shapes.option_unions ~compared ~cut_over
      ~modules:(List.map (fun (_, _, final, _, _, reached, _, _, index) -> (final, index, reached)) prepared)
  in
  let options = options_for [] in
  (* An `is option` line naming no type of its module, or in a cut-over
     module no option-shaped union, is a no-op: stop. *)
  (match
     Cut_over_shapes.option_lines_unmet shapes ~cut_over
       ~named_in:(fun m ->
         List.concat_map
           (fun (_, _, (final : Syntax.roc_module), _, _, _, _, _, _) ->
             if final.module_name = m then List.map (fun (d : Syntax.type_declaration) -> d.type_name) final.type_declarations else [])
           prepared)
       ~is_option:(fun q -> List.mem_assoc q options.Options.unions)
   with
   | [] -> ()
   | missing -> Tool_output.malformed "port/cut_over_shapes.txt: `is option` lines that name no option-shaped union the run names: %s" (String.concat ", " missing));
  (* The functions whose Err raises Fault (faults.ml), decided once for the run. *)
  let faults =
    Faults.decide ~cut_over ~entries
      ~fragments:
        (List.filter_map
           (fun (key, _) -> match String.index_opt key '.' with Some at -> Some (String.sub key 0 at, String.sub key (at + 1) (String.length key - at - 1)) | None -> None)
           fragments)
      ~modules:(List.map (fun (_, _, (final : Syntax.roc_module), _, _, _, _, _, _) -> (final, final.definitions)) prepared)
  in
  let environment_counted ~counts ?(builders = builders) ?(options = options) ?(totality = Totality.empty) ?(structural = []) (final : Syntax.roc_module) refusals index =
    (* The modules [final] sees (imports.ml); its code's types are theirs alone. *)
    let seen = Imports.seen_by ~imports_of:final_imports_of final.module_name in
    let seen_declared = Equality.declared_in ~modules:seen nameable_declared in
    {
      Translate.refusals;
      types = index;
      names;
      module_name = final.module_name;
      record_aliases = Translate.record_aliases final;
      weights;
      loop_depth = 0;
      recursion_groups = Module_report.components (Module_report.call_graph final);
      imported_aliases =
        List.concat_map
          (fun (other : Syntax.roc_module) ->
            if other.module_name = final.module_name || not (List.mem other.module_name seen) then []
            else List.map (fun (alias, fields) -> (other.module_name ^ "." ^ alias, fields)) (Translate.record_aliases other))
          finals;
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
                           match Module_report.own_name final.module_name n with
                           | Some f -> Some f
                           | None when n.qualifier = None && l.roc_module.module_name = final.module_name -> Some n.base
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
        List.filter_map
          (fun (d : Equality.declared) ->
            match d.declaration.definition.shape with
            | Syntax.Type_tag_union tags ->
              Some (d.qualified, List.sort compare (List.map (fun (t : Syntax.tag_type) -> t.tag_name) tags))
            | _ -> None)
          seen_declared;
      is_printer = List.mem final.module_name printers;
      alias_parameters = List.map (fun (d : Syntax.type_declaration) -> (d.type_name, List.length d.type_parameters)) final.type_declarations;
      pairs;
      uses_let_star = false;
      cut_over;
      cut_over_shapes = shapes;
      equality_declared = seen_declared;
      equality_wanted = [];
      structural_types = structural;
      builders;
      totality;
      named_arguments;
      parameter_annotations =
        List.concat_map
          (fun (other : Syntax.roc_module) ->
            List.filter_map
              (fun (d : Syntax.definition) ->
                match Option.map (fun (a : Syntax.type_expression) -> a.shape) d.annotation with
                | Some (Syntax.Type_function { parameters; _ }) -> Some ((other.module_name, d.definition_name), parameters)
                | _ -> None)
              other.definitions)
          finals;
      result_annotations =
        List.concat_map
          (fun (other : Syntax.roc_module) ->
            List.filter_map
              (fun (d : Syntax.definition) ->
                match Option.map (fun (a : Syntax.type_expression) -> a.shape) d.annotation with
                | Some (Syntax.Type_function { result; _ }) -> Some ((other.module_name, d.definition_name), result)
                | _ -> None)
              other.definitions)
          finals;
      options;
      faults;
      counts;
      current_definition = Translate.fresh_definition_state ();
      roc_can_scopes = Hashtbl.find_opt roc_can_scopes final.module_name;
    }
  in
  (* The count additions written as OCaml's `+` (counts.ml), decided once
     for the run over the translated modules' reached definitions, each
     `+` typed in its own module. *)
  let counts =
    let library_of module_name e =
      match List.find_opt (fun (_, (whole : Syntax.roc_module), _, _, _, _, _, _, _) -> whole.module_name = module_name) prepared with
      | Some (_, _, final, _, _, _, _, _, index) -> Translate.addition_library (environment_counted ~counts:Counts.empty final (Refusal.collector ()) index) e
      | None -> None
    in
    Counts.decide ~library_of
      ~definitions:
        (List.concat_map
           (fun (_, (whole : Syntax.roc_module), _, _, _, reached, _, _, _) ->
             if List.mem whole.module_name cut_over then [] else List.map (fun d -> (whole.module_name, d)) reached)
           prepared)
  in
  List.iter (fun (where, variable) -> Printf.printf "native int: %s %s (a U64 or I64 counter: a literal start, only `+ 1`)\n" where variable) counts.Counts.native_counters;
  List.iter (fun (key, why) -> Printf.printf "native int declined: %s: %s\n" key why) counts.declined;
  let environment_for ?builders ?options ?totality ?structural final refusals index =
    environment_counted ~counts ?builders ?options ?totality ?structural final refusals index
  in
  (* The functions that never raise (totality.ml), decided once for the run;
     a method call's builtin is read with each module's environment, made
     once a module. *)
  let totality =
    let method_builtins = Hashtbl.create 16 in
    let typed module_name =
      match Hashtbl.find_opt method_builtins module_name with
      | Some f -> f
      | None ->
        let f =
          match List.find_opt (fun (_, (whole : Syntax.roc_module), _, _, _, _, _, _, _) -> whole.module_name = module_name) prepared with
          | Some (_, _, final, _, _, _, _, _, index) -> Translate.totality_typed (environment_for final (Refusal.collector ()) index)
          | None -> Totality.untyped
        in
        Hashtbl.replace method_builtins module_name f;
        f
    in
    Totality.decide ~cut_over ~typed
      ~fragments:
        (List.filter_map
           (fun (key, _) -> match String.index_opt key '.' with Some at -> Some (String.sub key 0 at, String.sub key (at + 1) (String.length key - at - 1)) | None -> None)
           fragments)
      ~definitions:
        (List.concat_map
           (fun (_, (whole : Syntax.roc_module), _, _, _, reached, _, _, _) -> List.map (fun d -> (whole.module_name, d)) reached)
           prepared)
  in
  List.iter (fun (key, _) -> Printf.printf "fault raising: %s\n" key) faults.Faults.raising_functions;
  List.iter (fun (key, _) -> Printf.printf "fault catching: %s\n" key) faults.catching_functions;
  List.iter (fun (key, why) -> Printf.printf "fault result kept: %s: %s\n" key why) faults.results_kept;
  let translate ?builders ?options ?structural ?derived (path, _, final, _, _, _, _, _, index) refusals =
    let environment = environment_for ?builders ?options ?structural ~totality final refusals index in
    (* `js/roc/Parser.roc`, `kava/roc/KavaTypes.roc`: the source's folder and its file. *)
    let roc_name = Filename.concat (Filename.basename (Filename.dirname (Filename.dirname path))) (Filename.concat "roc" (Filename.basename path)) in
    let text = Emit.module_text ?derived environment ~roc_name ~fragments final in
    (environment, text)
  in
  let is_target (_, (whole : Syntax.roc_module), _, _, _, _, _, _, _) = List.mem whole.module_name targets in
  (* The derived equalities the run needs, once: what every target compares,
     and what their parts need. *)
  let needed =
    let roots =
      List.concat_map (fun p -> if is_target p then (fst (translate p (Refusal.collector ()))).Translate.equality_wanted else []) prepared
    in
    match Equality.closure names declared (List.fold_left (fun acc q -> if List.mem q acc then acc else acc @ [ q ]) [] roots) with
    | Ok needed when Cut_over_shapes.holders_among shapes needed = [] -> needed
    | Ok needed ->
      (* Equality.declared holds a holder's flat Roc fields, not its OCaml's. *)
      Printf.printf "equality: no derived equality for %s, whose fields port/cut_over_shapes.txt groups\n"
        (String.concat ", " (Cut_over_shapes.holders_among shapes needed));
      exit 1
    | Error failed ->
      Printf.printf "equality: no derived equality for %s\n" (String.concat ", " failed);
      exit 1
  in
  (* Which compared types `=` decides (equality.ml), once for the run; the
     rest keep their derived `_is_eq`. *)
  let structural = Equality.decide_structural ~cut_over names declared needed in
  List.iter (fun q -> Printf.printf "equality by `=`: %s\n" q) structural.structural_types;
  List.iter (fun (q, why) -> Printf.printf "equality derived: %s: %s\n" q why) structural.derived_kept;
  let structural = structural.structural_types in
  (* A builder whose type the run compares stays a Str. *)
  let builders = builders_for needed in
  (* A union the run compares stays plain. *)
  let options = options_for needed in
  List.iter (fun (q, (o : Options.option_union)) -> Printf.printf "option: %s (%s is Some, %s is None)\n" q o.some_tag o.none_tag) options.unions;
  List.iter (fun (q, why) -> Printf.printf "option declined: %s: %s\n" q why) options.declined;
  List.iter (fun tag -> Printf.printf "optional error: %s (a Try whose error is %s alone is an option)\n" tag tag) options.option_error_tags;
  (* Run-wide (docs/PLAN.md, "Run-wide decisions"): one use declines the
     tag's option for every module of the run, so the line names the use. *)
  List.iter
    (fun (tag, why) -> Printf.printf "optional error declined: %s: %s; so every Try whose error is %s alone, in every module of the run, stays a result\n" tag why tag)
    options.error_tags_declined;
  List.iter (fun tag -> Printf.printf "dead tag: %s (no code builds it; gone from its union and its match arms)\n" tag) dead_tags.Dead_tags.dead_tags;
  List.iter (fun (tag, why) -> Printf.printf "unbuilt tag kept: %s: %s\n" tag why) dead_tags.kept_unbuilt;
  let stopped =
    List.filter
      (fun ((path, (whole : Syntax.roc_module), _, named, ambiguous, reached, unreachable, reader_refusals, _) as p) ->
        if not (is_target p) then false
        else begin
          let source_lines = Array.of_list (Tool_output.read_lines path) in
          let file_name = Filename.basename path in
          List.iter
            (fun (d : Syntax.type_declaration) -> Printf.printf "named type: %s, %s\n" d.type_name (Option.value d.named_for ~default:""))
            named;
          let refusals = reader_refusals in
          List.iter (fun (t, candidates) -> Refusal.refuse refusals (Refusal.Ambiguous_shape candidates) t) ambiguous;
          let derived = Equality.functions_text ~structural ~cut_over ~from:(Equality.Module whole.module_name) names declared needed in
          let _, text = translate ~builders ~options ~structural ?derived p refusals in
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
          Module_report.print ~file_name ~line_count:(Array.length source_lines) whole;
          Printf.printf "reachable from port/entry_points.txt: %d definitions; unreachable, not translated: %d%s\n"
            (List.length reached) (List.length unreachable)
            (if unreachable = [] then ""
             else " (" ^ String.concat ", " (List.map (fun (d : Syntax.definition) -> d.definition_name) unreachable) ^ ")");
          let out_path = Filename.concat out_folder (Names.ocaml_file names whole.module_name) in
          match text with
          | Some text when refused = [] ->
            write_with_names out_path text;
            Printf.printf "wrote %s\n\n" out_path;
            false
          | _ ->
            Printf.printf "wrote nothing for %s: %d refusals\n\n" whole.module_name (List.length refused);
            true
        end)
      prepared
  in
  (* The shape census over the layer's declared types and reached functions. *)
  Census.print
    (Census.findings ~shapes declared
       (List.concat_map
          (fun (_, (whole : Syntax.roc_module), _, _, _, reached, _, _, _) -> List.map (fun d -> (whole.module_name, d)) reached)
          prepared));
  (* equality.ml: the needed equalities of the modules past their cutover. *)
  (match Equality.functions_text ~structural ~cut_over ~from:Equality.Equality_module names declared needed with
   | None -> Printf.printf "equality: none needed outside the generated modules\n"
   | Some text ->
     let out_path = Filename.concat out_folder "equality.ml" in
     let text =
       "(* Generated by the transpiler (transpiler/equality.ml): Roc's derived\n   equality for the compared types of modules past their cutover. Never\n   edited by hand. *)\n\n" ^ (if Emit.names_library text then "open Roc\n\n" else "") ^ text ^ "\n"
     in
     write_with_names out_path text;
     Printf.printf "equality: %s\n" out_path);
  Printf.printf "faults: %d raising, %d catching, %d results kept (the `fault` lines above name them)\n"
    (List.length faults.raising_functions) (List.length faults.catching_functions) (List.length faults.results_kept);
  if stopped <> [] then exit 1

let () =
  match Sys.argv with
  | [| _; flat_path; types_path; port_folder; hand_folder; roc_version; out_folder; cut_over; targets |] -> (
    try
      if not (Sys.file_exists hand_folder && Sys.is_directory hand_folder) then
        Tool_output.malformed "the hand folder %s is no folder" hand_folder;
      run ~flat_path ~types_path ~port_folder ~hand_folder ~roc_version ~out_folder ~cut_over:(words cut_over) ~targets:(words targets)
    with Tool_output.Malformed message ->
      prerr_endline ("transpile: " ^ message);
      exit 1)
  | _ ->
    prerr_endline ("usage: " ^ usage);
    exit 2
