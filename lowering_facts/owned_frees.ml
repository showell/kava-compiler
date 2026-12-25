module B = Program_facts.Binding_table

type owner = { binding : Binding.t; name : string; mode : Ownership_facts.held_mode; function_name : string }

type t = {
  owners : owner list;
  handovers : Ownership_facts.handover list;
  held_sites : (int, unit) Hashtbl.t;
  owner_bindings : unit B.t;
  held_bindings : unit B.t;
  moved : (int * int, unit) Hashtbl.t;
}

let none = { owners = []; handovers = []; held_sites = Hashtbl.create 1; owner_bindings = B.create 1; held_bindings = B.create 1; moved = Hashtbl.create 1 }

let is_owned_block (form : Escapes.form) : bool =
  match form with
  | Array_literal | Object_literal | Split | Array_sliced | Boxed -> true
  | Text_joined | Text_appended | Templated | Sliced | Joined | Remade | Grown -> false

let is_in_held held_bindings (e : Ast.expression) : bool = List.exists (fun b -> B.mem held_bindings b) (Ownership_freeze.roots e)

let is_storing_method key : bool =
  match Receiver_writes.of_method key with Some w -> w.stores_arguments | None -> false

let of_program (read : Kava_program.read) (facts : Program_facts.t) (escapes : Escapes.t) : t =
  let found = read.typed.ruled.owned.found in
  let function_names = Hashtbl.create 16 in
  List.iter
    (fun (f : Program_facts.top_function) -> Hashtbl.replace function_names f.definition.number f.definition.name)
    facts.function_order;
  let is_owner_mode (mode : Ownership_facts.held_mode) : bool =
    match mode with Owned | Owned_const -> true | In_out | Lent -> false
  in
  let owners =
    List.filter_map
      (fun (h : Ownership_facts.held) ->
        if not (is_owner_mode h.mode) then None
        else
          let function_name =
            match h.owner with
            | None -> "_start"
            | Some number -> Option.value ~default:"a nested function" (Hashtbl.find_opt function_names number)
          in
          Some { binding = h.binding; name = h.name; mode = h.mode; function_name })
      found.held
  in
  let owner_bindings = B.create 16 and held_bindings = B.create 16 in
  List.iter (fun o -> B.replace owner_bindings o.binding ()) owners;
  List.iter (fun (h : Ownership_facts.held) -> match h.mode with Owned | Owned_const | In_out -> B.replace held_bindings h.binding () | Lent -> ()) found.held;
  let held_sites = Hashtbl.create 16 in
  let rec new_value (e : Ast.expression) =
    (match Escapes.site_index escapes e, Escapes.site_at escapes e with
     | Some n, Some s when is_owned_block s.form -> Hashtbl.replace held_sites n ()
     | _ -> ());
    match e with
    | Array_lit (items, _) -> List.iter (function Ast.Single x -> new_value x | Spread _ -> ()) items
    | Object_lit (parts, _) -> List.iter (function Ast.Field { value; _ } -> new_value value | Object_spread _ -> ()) parts
    | Conditional (_, yes, no) | Logical (_, yes, no) -> new_value yes; new_value no
    | _ -> ()
  in
  let visit (node : Tree_nodes.node) =
    match node with
    | A_statement ((Declare _ | Declare_owned _) as declaring) -> let declarators = Ast.declarators declaring in
        List.iter
          (fun (d : Ast.declarator) ->
            match d.pattern, d.init with
            | Leaf (To_name (_, Local { binding; _ }, _)), Some (Plain_value init | Handed_value init) when B.mem owner_bindings binding -> new_value init
            | _ -> ())
          declarators
    | A_write (Assign { target = To_name (_, Local { binding; _ }, _); value = (Plain_value value | Handed_value value); _ }) when B.mem owner_bindings binding -> new_value value
    | A_write (Assign { target = To_member (receiver, _) | To_index { receiver; _ }; value = (Plain_value value | Handed_value value); _ })
      when is_in_held held_bindings receiver -> new_value value
    | An_expression (Call { callee = Member { receiver; key; _ }; arguments; _ })
      when is_storing_method key && is_in_held held_bindings receiver -> let arguments = Ast.argument_elements arguments in
        List.iter (function Ast.Single x -> new_value x | Spread _ -> ()) arguments
    | An_expression (Call { callee = Name (_, Local { binding; _ }, _); arguments; _ }) when Program_facts.Binding_table.mem facts.functions binding -> let arguments = Ast.argument_elements arguments in
        let _, (f : Program_facts.top_function) = Program_facts.Binding_table.find facts.functions binding in
        List.iteri
          (fun i argument -> match argument with Ast.Single x when B.mem owner_bindings (Binding.nth f.definition.base i) -> new_value x | _ -> ())
          arguments
    | _ -> ()
  in
  Tree_nodes.iter visit read.compilers_tree.statements;
  let ownership = Ownership_facts.facts read.typed.ruled.owned.types in
  List.iter
    (fun (f : Program_facts.top_function) ->
      if (Ownership_facts.result_at ownership f.definition.position).is_owned then
        Tree_nodes.iter (function A_statement (Return value) -> new_value value | _ -> ()) f.definition.statements)
    facts.function_order;
  let handovers = List.filter (fun (h : Ownership_facts.handover) -> B.mem owner_bindings h.binding) found.handovers in
  let moved = Hashtbl.create 16 in
  List.iter
    (fun (h : Ownership_facts.handover) ->
      match h.into with
      | Captured -> ()
      | Returned | Bound _ | Unpacked | Stored | Own_argument _ | Printed -> Hashtbl.replace moved (Binding.to_int h.binding, h.at.offset) ())
    handovers;
  { owners; handovers; held_sites; owner_bindings; held_bindings; moved }

let is_owner_held t n : bool = Hashtbl.mem t.held_sites n

let is_owner t binding : bool = B.mem t.owner_bindings binding

let is_held t binding : bool = B.mem t.held_bindings binding

let is_held_place t (receiver : Ast.expression) : bool =
  match Ownership_freeze.roots receiver with [] -> false | roots -> List.for_all (is_held t) roots

let is_moved t binding offset : bool = Hashtbl.mem t.moved (Binding.to_int binding, offset)

let owner_functions t = List.sort_uniq compare (Long_lists.map (fun o -> o.function_name) t.owners)

let mode_text (mode : Ownership_facts.held_mode) =
  match mode with Owned -> "own" | Owned_const -> "own const" | In_out -> "inout" | Lent -> "lent"

let into_text (into : Ownership_facts.into) =
  match into with
  | Returned -> "returned"
  | Bound _ -> "bound"
  | Unpacked -> "unpacked"
  | Stored -> "stored"
  | Own_argument _ -> "an own argument"
  | Printed -> "printed"
  | Captured -> "captured"

let dump t (escapes : Escapes.t) =
  let b = Buffer.create 1024 in
  List.iter (fun o -> Buffer.add_string b (Printf.sprintf "owner %s %s %s\n" o.function_name (mode_text o.mode) o.name)) t.owners;
  List.iter
    (fun (h : Ownership_facts.handover) ->
      Buffer.add_string b (Printf.sprintf "handover %s %d:%d -> %s\n" h.name h.at.line h.at.column (into_text h.into)))
    t.handovers;
  List.iteri
    (fun n (s : Escapes.site) ->
      if is_owner_held t n then Buffer.add_string b (Printf.sprintf "owner-held %s %s\n" s.owner (Escapes.form_text s.form)))
    (Escapes.sites escapes);
  Buffer.contents b
