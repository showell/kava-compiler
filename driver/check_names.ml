(* The transpiler's output, checked against what it meant (docs/PLAN.md,
   "Checking the emitted OCaml"). For each generated module with a names
   table (`parser.names`, transpiler/provenance.ml), this reads the build's
   typed tree (`parser.cmt`) and holds OCaml's own resolution of every
   identifier to the table:

   - a Roc read reaches the OCaml binder of the Roc binding the walk's
     model of Roc's scoping names (translate.ml, `name_resolution`; its
     rules cite Roc's Can.zig), and a var's read reaches a binder holding
     the version Roc's order gives it there (a ref holds every version);
   - a module value (`M.x`, a derived equality) reaches M's top-level binder
     of it, and no later top-level binder hides that binder (a hidden
     export, which another module's read would reach);
   - a generated read reaches its own generated binder;
   - a Stdlib value the text calls unqualified (`not`, `ref`, `raise`)
     reaches Stdlib;
   - a local identifier, read or binder, with no provenance fails, and so
     does an Unresolved one.

   A qualified path to a module of the run carries its Module_value, and
   must reach that module's exported (last) top-level binder of it; one to
   a module of the build with no table (the context, compiler/'s cut-over
   modules) is held by OCaml's typing alone. A qualified path with no
   provenance must start at the support library (`Roc`, which the emitted
   text opens) or `Stdlib`: an exact list.

     check_names.exe <folder of .cmt files> <folder of .names tables>

   Every .ml in the tables' folder must have its table. It prints each failure, a line for each module (`checked parser: N
   reads, M mismatches`), then `names checked: N reads, M mismatches`, then
   the fault order check's line (fault_order.ml), and exits 1 on any
   failure of either. *)

open Typedtree

type binder = { spelling : string; location : Location.t; top_level : bool }

let place (l : Location.t) = Printf.sprintf "%s:%d:%d" (Filename.basename l.loc_start.pos_fname) l.loc_start.pos_lnum (l.loc_start.pos_cnum - l.loc_start.pos_bol + 1)

let describe = Provenance.to_line

(* The roots an unlabelled qualified path may start at. *)
let unlabelled_roots = [ "Roc"; "Stdlib" ]

let read_structure cmt_path =
  match (Cmt_format.read_cmt cmt_path).cmt_annots with
  | Implementation s -> s
  | _ -> failwith (cmt_path ^ ": not an implementation")

let read_provenances names_path =
  let table = Hashtbl.create 1024 in
  List.iter (fun (e : Provenance.entry) -> Hashtbl.replace table e.offset e) (Provenance.read_table names_path);
  fun (l : Location.t) -> Option.map (fun (e : Provenance.entry) -> e.provenance) (Hashtbl.find_opt table l.loc_start.pos_cnum)

(* A module's exports: each top-level spelling's last binder's provenance. *)
let module_exports ~cmt_path ~names_path =
  let binder_provenance = read_provenances names_path in
  let exports = Hashtbl.create 64 in
  List.iter
    (fun item ->
      match item.str_desc with
      | Tstr_value (_, bindings) ->
        List.iter (fun vb -> match vb.vb_pat.pat_desc with Tpat_var (_, name) -> Hashtbl.replace exports name.txt (binder_provenance name.loc) | _ -> ()) bindings
      | _ -> ())
    (read_structure cmt_path).str_items;
  exports

(* [run_exports]: each module of the run (one with a table) by its OCaml
   unit name, with its exports; [context_units]: the build's other units. *)
let check_module ~run_exports ~context_units ~cmt_path ~names_path =
  let table = Hashtbl.create 1024 in
  List.iter (fun (e : Provenance.entry) -> Hashtbl.replace table e.offset e) (Provenance.read_table names_path);
  let provenance_at (l : Location.t) = Hashtbl.find_opt table l.loc_start.pos_cnum in
  let structure = read_structure cmt_path in
  let failures = ref [] in
  let fail message = failures := message :: !failures in
  (* Every binder, by its ident; and the Roc bindings' OCaml binders, by the Roc node. *)
  let binders = Hashtbl.create 1024 in
  let roc_binders = Hashtbl.create 1024 in
  let top_level = Hashtbl.create 64 in
  List.iter
    (fun item ->
      match item.str_desc with
      | Tstr_value (_, bindings) ->
        List.iter (fun vb -> match vb.vb_pat.pat_desc with Tpat_var (id, _) -> Hashtbl.replace top_level id () | _ -> ()) bindings
      | _ -> ())
    structure.str_items;
  (* A hidden export: a later top-level binder spelled like an earlier
     module value (`let limit = ... let limit = ...`). The module still
     builds and its own reads may be right, but another module's read of
     the earlier value now reaches the later one. *)
  let exported = Hashtbl.create 64 in
  List.iter
    (fun item ->
      match item.str_desc with
      | Tstr_value (_, bindings) ->
        List.iter
          (fun vb ->
            match vb.vb_pat.pat_desc with
            | Tpat_var (_, name) ->
              let provenance = Option.map (fun (e : Provenance.entry) -> e.provenance) (provenance_at name.loc) in
              (match Hashtbl.find_opt exported name.txt with
               | Some (earlier_loc, Some (Provenance.Module_value earlier)) when provenance <> Some (Provenance.Module_value earlier) ->
                 fail
                   (Printf.sprintf "%s: the top-level `%s` (%s) hides `%s` bound at %s (module-value %s), which another module's read of %s would reach no more"
                      (place name.loc) name.txt
                      (match provenance with Some p -> describe p | None -> "no provenance")
                      name.txt (place earlier_loc) earlier earlier)
               | _ -> ());
              Hashtbl.replace exported name.txt (name.loc, provenance)
            | _ -> ())
          bindings
      | _ -> ())
    structure.str_items;
  let add_binder ident (name : string Location.loc) =
    let b = { spelling = name.txt; location = name.loc; top_level = Hashtbl.mem top_level ident } in
    Hashtbl.replace binders ident b;
    match provenance_at name.loc with
    | Some { provenance = Roc_binder node; _ } -> Hashtbl.add roc_binders node b
    | Some _ -> ()
    | None -> fail (Printf.sprintf "%s: the binder `%s` has no provenance" (place name.loc) name.txt)
  in
  let pattern_iterator =
    { Tast_iterator.default_iterator with
      pat =
        (fun (type k) sub (p : k general_pattern) ->
          (match p.pat_desc with
           | Tpat_var (id, name) -> add_binder id name
           | Tpat_alias (_, id, name) -> add_binder id name
           | _ -> ());
          Tast_iterator.default_iterator.pat sub p) }
  in
  pattern_iterator.structure pattern_iterator structure;
  let reads = ref 0 in
  let binder_text (b : binder) =
    Printf.sprintf "`%s` bound at %s (%s)" b.spelling (place b.location)
      (match provenance_at b.location with Some e -> describe e.provenance | None -> "no provenance")
  in
  let roc_binding_text node =
    match Hashtbl.find_all roc_binders node with
    | [] -> Printf.sprintf "Roc binding %d, which no OCaml binder carries" node
    | bs -> Printf.sprintf "Roc binding %d, bound at %s" node (String.concat ", " (List.map (fun b -> place b.location) bs))
  in
  let check_read (path : Path.t) (l : Location.t) =
    incr reads;
    let provenance = Option.map (fun (e : Provenance.entry) -> e.provenance) (provenance_at l) in
    let spelling = Path.name path in
    let mismatch why = fail (Printf.sprintf "%s: the read `%s` (%s) %s" (place l) spelling (match provenance with Some p -> describe p | None -> "no provenance") why) in
    match (path, provenance) with
    | Pident id, _ when not (Hashtbl.mem binders id) -> mismatch "reaches no binder of this module"
    | Pident _, None -> mismatch "is local and has no provenance"
    | Pident id, Some provenance -> (
      let reached = Hashtbl.find binders id in
      let reached_provenance = Option.map (fun (e : Provenance.entry) -> e.provenance) (provenance_at reached.location) in
      match (provenance, reached_provenance) with
      | Roc_read node, Some (Roc_binder bound) when node = bound -> ()
      | Roc_read node, _ -> mismatch (Printf.sprintf "reaches %s, but Roc reads %s" (binder_text reached) (roc_binding_text node))
      | Roc_var_read { var; _ }, Some (Roc_var_binder { var = bound; version = None }) when var = bound -> ()
      | Roc_var_read { var; version }, Some (Roc_var_binder { var = bound; version = Some held }) when var = bound && version = held -> ()
      | Roc_var_read { var; version }, _ ->
        mismatch (Printf.sprintf "reaches %s, but Roc reads var %d at its version %d" (binder_text reached) var version)
      | Module_value name, Some (Module_value bound) when name = bound && reached.top_level -> ()
      | Module_value name, _ -> mismatch (Printf.sprintf "reaches %s, not the top-level %s" (binder_text reached) name)
      | Generated_read n, Some (Generated_binder bound) when n = bound -> ()
      | Generated_read _, _ -> mismatch (Printf.sprintf "reaches %s, not its generated binder" (binder_text reached))
      | Stdlib_value name, _ -> mismatch (Printf.sprintf "reaches %s, not %s" (binder_text reached) name)
      | Unresolved _, _ -> mismatch "has no resolution from the transpiler"
      | (Roc_binder _ | Roc_var_binder _ | Generated_binder _), _ -> mismatch "is recorded as a binder")
    | _, None ->
      let root = Ident.name (Path.head path) in
      if not (List.mem root unlabelled_roots) then mismatch (Printf.sprintf "is qualified by %s, which is neither the support library nor Stdlib, and has no provenance" root)
    | _, Some (Stdlib_value name) when Path.name path = name -> ()
    | Pdot (Pident unit, field), Some (Module_value name) -> (
      match Hashtbl.find_opt run_exports (Ident.name unit) with
      | Some exports -> (
        match Hashtbl.find_opt exports field with
        | Some (Some (Provenance.Module_value bound)) when bound = name -> ()
        | Some found ->
          mismatch
            (Printf.sprintf "reaches `%s.%s` (%s), not the top-level %s" (Ident.name unit) field
               (match found with Some p -> describe p | None -> "no provenance") name)
        | None -> mismatch (Printf.sprintf "reaches `%s.%s`, which that module doesn't export" (Ident.name unit) field))
      | None when List.mem (Ident.name unit) context_units -> ()
      | None -> mismatch (Printf.sprintf "reaches `%s.%s`, not a module of the run or its context, for %s" (Ident.name unit) field name))
    | _, Some _ -> mismatch "is qualified, and its provenance isn't a module value"
  in
  let read_iterator =
    { Tast_iterator.default_iterator with
      expr =
        (fun sub e ->
          (* The identifier's own place: a parenthesized read's exp_loc takes in its parentheses. *)
          (match e.exp_desc with Texp_ident (path, name, _) -> check_read path name.loc | _ -> ());
          Tast_iterator.default_iterator.expr sub e) }
  in
  read_iterator.structure read_iterator structure;
  (!reads, List.rev !failures)

let () =
  match Sys.argv with
  | [| _; cmt_folder; generated |] ->
    let modules =
      List.sort compare (List.filter (fun f -> Filename.check_suffix f ".names") (Array.to_list (Sys.readdir generated)))
    in
    if modules = [] then (prerr_endline ("check_names: no .names table in " ^ generated); exit 1);
    (* Every generated module has its table: one without is unchecked. *)
    Array.iter
      (fun f ->
        if Filename.check_suffix f ".ml" && not (List.mem (Filename.remove_extension f ^ ".names") modules) then (
          prerr_endline ("check_names: " ^ Filename.concat generated f ^ " has no .names table, so its names can't be checked");
          exit 1))
      (Sys.readdir generated);
    let module_cmt names =
      let cmt_path = Filename.concat cmt_folder (Filename.remove_extension names ^ ".cmt") in
      if not (Sys.file_exists cmt_path) then (prerr_endline ("check_names: no " ^ cmt_path); exit 1);
      cmt_path
    in
    let unit_name file = String.capitalize_ascii (Filename.remove_extension file) in
    let run_exports = Hashtbl.create 16 in
    List.iter
      (fun names -> Hashtbl.replace run_exports (unit_name names) (module_exports ~cmt_path:(module_cmt names) ~names_path:(Filename.concat generated names)))
      modules;
    let context_units =
      List.filter_map
        (fun f -> if Filename.check_suffix f ".cmt" && not (Hashtbl.mem run_exports (unit_name f)) then Some (unit_name f) else None)
        (Array.to_list (Sys.readdir cmt_folder))
    in
    (* The fault order check (fault_order.ml) reads the same typed trees;
       its functions raising Fault are found over every module at once. *)
    let units = List.map (fun names -> (unit_name names, read_structure (module_cmt names))) modules in
    let raising = Fault_order.raising_functions units in
    (* A module's line counts its name and order failures together as its
       mismatches (the fixtures read it). *)
    let reads, failures, constructs, unordered =
      List.fold_left
        (fun (reads, failures, constructs, unordered) names ->
          let base = Filename.remove_extension names in
          let cmt_path = module_cmt names in
          let r, f = check_module ~run_exports ~context_units ~cmt_path ~names_path:(Filename.concat generated names) in
          let c, u = Fault_order.unordered raising (List.assoc (unit_name names) units) in
          List.iter print_endline (f @ u);
          Printf.printf "checked %s: %d reads, %d mismatches\n" base r (List.length f + List.length u);
          (reads + r, failures @ f, constructs + c, unordered @ u))
        (0, [], 0, []) modules
    in
    Printf.printf "names checked: %d reads, %d mismatches\n" reads (List.length failures);
    Printf.printf "fault order checked: %d constructs, %d functions raising Fault, %d unordered\n" constructs
      (Hashtbl.length raising.Fault_order.idents) (List.length unordered);
    if failures <> [] || unordered <> [] then exit 1
  | _ ->
    prerr_endline "usage: check_names.exe <folder of .cmt files> <folder of .names tables>";
    exit 2
