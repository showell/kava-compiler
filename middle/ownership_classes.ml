(* What the ownership rules know of a program's classes, for A1's
   allow-list (docs/ITEM_LOANS.md, rule 4 and rule 7's own methods):
   ownership_classes.mli says what each part is. *)

module String_set = Set.Make (String)

type made = { statements : Ast.statement list; position : Lexer.source_position }

type t = { makes_new : String_set.t; classes : String_set.t; owned_methods : String_set.t; program_methods : String_set.t; changing_methods : String_set.t }

(* Every function the tree writes, by its number. *)
let functions_by_number (tree : Ast.program) ~literal_methods =
  let found = Hashtbl.create 64 in
  Tree_nodes.iter
    (fun node ->
      match node with
      | An_expression (Function definition) ->
        Hashtbl.replace found definition.number { statements = definition.statements; position = definition.position }
      | A_statement (Function_declaration { definition; _ }) ->
        Hashtbl.replace found definition.number { statements = definition.statements; position = definition.position }
      | An_expression (Object_lit (parts, _)) ->
        List.iter
          (fun (part : Ast.object_part) ->
            match part with Field { key; value = Function definition } -> literal_methods := (key, definition.number) :: !literal_methods | _ -> ())
          parts
      | _ -> ())
    tree.statements;
  found

let is_scalar (shape : Kava_types.shape) : bool = match shape with Number | Whole _ | Text | Boolean | Big -> true | _ -> false

let of_program (resolved : Resolve.resolved_program) (reader : Reader_facts.t) ~(is_owned_result : Lexer.source_position -> bool)
    ~(is_changing_builtin : string -> bool) : t =
  let literal_methods = ref [] in
  let functions = functions_by_number resolved.tree ~literal_methods in
  let entries = Class_desugaring.Offset_map.fold (fun _ (entry : Class_desugaring.class_entry) all -> entry :: all) resolved.classes [] in
  (* Each class by its name, the first in [entries] as find_opt reads them:
     a table, not a scan of the classes at each step of a lineage. *)
  let by_name = Hashtbl.create 16 in
  List.iter (fun (entry : Class_desugaring.class_entry) -> if not (Hashtbl.mem by_name entry.class_name) then Hashtbl.replace by_name entry.class_name entry) entries;
  let entry_named name = Hashtbl.find_opt by_name name in
  (* The class and its ancestors, nearest first; a parent the program
     doesn't declare ends the list, and the class is then never new. *)
  (* The names seen up the chain, in a table, not a list scanned at each
     step. *)
  let rec lineage name seen =
    if Hashtbl.mem seen name then None
    else
      match entry_named name with
      | None -> None
      | Some entry -> (
        match entry.parent_name with
        | None -> Some [ entry ]
        | Some parent -> Hashtbl.replace seen name (); Option.map (fun above -> entry :: above) (lineage parent seen))
  in
  let class_fields name =
    List.filter_map
      (fun (field : Reader_facts.typed_field) -> if field.class_name = Some name then Some field.shape else None)
      reader.typed_fields
  in
  (* A field of a type that can change, given a value where it is declared:
     the constructor stores it, and nothing here judges it new. *)
  let has_kept_initializer name : bool =
    List.exists
      (fun (field : Reader_facts.typed_field) ->
        field.class_name = Some name && (not (is_scalar field.shape)) && match field.value with Initialized _ -> true | Uninitialized _ -> false)
      reader.typed_fields
  in
  let does_nothing number =
    match Hashtbl.find_opt functions number with
    | Some made -> made.position.origin = Desugared || made.statements = []
    | None -> false
  in
  let instance_methods (entry : Class_desugaring.class_entry) =
    List.filter (fun (each : Class_desugaring.class_method) -> not each.is_static) entry.own_methods
  in
  let is_made_new name : bool =
    match lineage name (Hashtbl.create 8) with
    | None -> false
    | Some line ->
      let fields = List.concat_map (fun (entry : Class_desugaring.class_entry) -> class_fields entry.class_name) line in
      let all_scalar = fields <> [] && List.for_all is_scalar fields in
      let keeps_nothing =
        List.for_all
          (fun (entry : Class_desugaring.class_entry) ->
            instance_methods entry = [] && does_nothing entry.constructor_number && not (has_kept_initializer entry.class_name))
          line
      in
      all_scalar || keeps_nothing
  in
  let classes = String_set.of_list (Long_lists.map (fun (entry : Class_desugaring.class_entry) -> entry.class_name) entries) in
  let makes_new = String_set.filter is_made_new classes in
  let owned, plain =
    List.fold_left
      (fun (owned, plain) (entry : Class_desugaring.class_entry) ->
        List.fold_left
          (fun (owned, plain) (each : Class_desugaring.class_method) ->
            match Hashtbl.find_opt functions each.method_number with
            | Some made when is_owned_result made.position -> (String_set.add each.method_name owned, plain)
            | _ -> (owned, String_set.add each.method_name plain))
          (owned, plain) (instance_methods entry))
      (String_set.empty, String_set.empty) entries
  in
  (* A class's methods are object literal fields once desugared: the
     literal methods are the others. *)
  let class_numbers =
    List.concat_map (fun (entry : Class_desugaring.class_entry) -> Long_lists.map (fun (each : Class_desugaring.class_method) -> each.method_number) entry.own_methods) entries
  in
  let literal_methods =
    String_set.of_list (List.filter_map (fun (key, number) -> if List.mem number class_numbers then None else Some key) !literal_methods)
  in
  let class_methods = String_set.union owned plain in
  (* A method that stores into `this` at any depth, or calls a builtin's
     changing method on it or a part of it. *)
  let rec is_this (code : Ast.expression) : bool =
    match code with
    | Name ("this", _, _) -> true
    | Member { receiver; _ } | Index { receiver; _ } | Optional_member { receiver; _ } | Optional_index { receiver; _ } -> is_this receiver
    | Chain inner -> is_this inner
    | _ -> false
  in
  let changes_this (made : made) : bool =
    let found = ref false in
    Tree_nodes.iter
      (fun node ->
        match node with
        | An_expression (Assign { target = To_member (receiver, _) | To_index { receiver; _ }; _ })
        | An_expression (Update { target = To_member (receiver, _) | To_index { receiver; _ }; _ }) ->
          if is_this receiver then found := true
        | An_expression (Call { callee = Member { receiver; key; _ }; _ }) -> if is_changing_builtin key && is_this receiver then found := true
        | _ -> ())
      made.statements;
    !found
  in
  let changing =
    List.fold_left
      (fun changing (entry : Class_desugaring.class_entry) ->
        List.fold_left
          (fun changing (each : Class_desugaring.class_method) ->
            match Hashtbl.find_opt functions each.method_number with
            | Some made when changes_this made -> String_set.add each.method_name changing
            | _ -> changing)
          changing (instance_methods entry))
      String_set.empty entries
  in
  { makes_new; classes; owned_methods = String_set.diff owned (String_set.union plain literal_methods);
    program_methods = String_set.union class_methods literal_methods; changing_methods = changing }

let none =
  { makes_new = String_set.empty; classes = String_set.empty; owned_methods = String_set.empty; program_methods = String_set.empty; changing_methods = String_set.empty }

let is_class classes name : bool = String_set.mem name classes.classes
let makes_new classes name = String_set.mem name classes.makes_new
let is_owned_method classes name : bool = String_set.mem name classes.owned_methods
let is_program_method classes name : bool = String_set.mem name classes.program_methods
let is_changing_method classes name : bool = String_set.mem name classes.changing_methods
