(* Reachability: a layer translates only what its entry points reach
   (docs/PLAN.md). The entry points are port/entry_points.txt's lines,
   `Module.function`; the graph is every call between the run's modules,
   plus `==` on a nominal type, which reaches that type's own is_eq. *)

open Syntax

(* A module of the run, with its checked types. *)
type layer_module = { roc_module : roc_module; index : Checked_types.index }

(* port/entry_points.txt: one `Module.function` a line, `#` for a comment. *)
let read_entry_points path =
  List.filter_map
    (fun line ->
      let line = String.trim line in
      if line = "" || line.[0] = '#' then None
      else
        match String.index_opt line '.' with
        | Some at -> Some (String.sub line 0 at, String.sub line (at + 1) (String.length line - at - 1))
        | None -> Tool_output.malformed "%s: not `Module.function`: %S" path line)
    (Tool_output.read_lines path)

(* Every expression inside an expression, itself first. *)
let rec subexpressions (e : expression) =
  let inner =
    match e.shape with
    | Block statements -> List.concat_map Translate.statement_parts statements
    | _ -> Translate.parts e
  in
  e :: List.concat_map subexpressions inner

(* The definitions one definition reaches: by name, and through `==`. *)
let edges (layer : layer_module list) (m : layer_module) (d : definition) =
  let defined module_name name =
    List.exists
      (fun l -> l.roc_module.module_name = module_name && List.exists (fun x -> x.definition_name = name) l.roc_module.definitions)
      layer
  in
  let by_name =
    List.concat_map
      (fun (n : name) ->
        let own_unqualified =
          if n.qualifier = None && defined m.roc_module.module_name n.base then [ (m.roc_module.module_name, n.base) ] else []
        in
        own_unqualified
        @ List.filter_map
            (fun l ->
              match Module_report.own_name l.roc_module.module_name n with
              | Some name when defined l.roc_module.module_name name -> Some (l.roc_module.module_name, name)
              | _ -> None)
            layer)
      (Module_report.names_read d.definition_value)
  in
  let by_equality =
    List.concat_map
      (fun (e : expression) ->
        match e.shape with
        | Binary { operator = Equal | Not_equal; left; _ } -> (
          let rec typed (x : expression) =
            match x.shape with Parenthesized inner -> typed inner | _ -> Option.bind x.span (Checked_types.expression_type m.index)
          in
          match typed left with
          | Some (Checked_type.Named qualified) -> (
            match String.index_opt qualified '.' with
            | Some at ->
              let module_name = String.sub qualified 0 at
              and type_name = String.sub qualified (at + 1) (String.length qualified - at - 1) in
              if defined module_name (type_name ^ ".is_eq") then [ (module_name, type_name ^ ".is_eq") ] else []
            | None -> [])
          | _ -> [])
        | _ -> [])
      (subexpressions d.definition_value)
  in
  by_name @ by_equality

(* The (module, definition) pairs the entry points reach. *)
let reachable (layer : layer_module list) entries =
  let seen = Hashtbl.create 256 in
  let find (module_name, name) =
    List.find_map
      (fun l ->
        if l.roc_module.module_name <> module_name then None
        else Option.map (fun d -> (l, d)) (List.find_opt (fun d -> d.definition_name = name) l.roc_module.definitions))
      layer
  in
  let rec visit key =
    if not (Hashtbl.mem seen key) then
      match find key with
      | None -> ()
      | Some (m, d) ->
        Hashtbl.replace seen key ();
        List.iter visit (edges layer m d)
  in
  List.iter visit entries;
  fun module_name name -> Hashtbl.mem seen (module_name, name)
