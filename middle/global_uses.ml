open Ast

type uses = {
  reads : (int, unit) Hashtbl.t;
  new_values : (int, unit) Hashtbl.t;
  names : Binding.t list;
}

type t = {
  by_function : (int, uses) Hashtbl.t;
  named : Binding.t list;
  named_ids : (int, unit) Hashtbl.t;
  given_new_values : (int, unit) Hashtbl.t;
}

let id binding = Binding.to_int binding

let top_level_variables (program : program) : Binding.t list =
  let declared_functions = Hashtbl.create 16 in
  List.iter
    (fun (statement : statement) ->
      match statement with
      | Function_declaration { slot = Local { binding; _ }; _ } -> Hashtbl.replace declared_functions (id binding) ()
      | _ -> ())
    program.statements;
  let found = ref [] in
  (match program.scope with
   | Some { names; base } ->
       List.iteri (fun i _ -> let b = Binding.nth base i in if not (Hashtbl.mem declared_functions (id b)) then found := b :: !found) names
   | None -> ());
  List.rev !found

let of_program (program : program) : t =
  let top_level = Hashtbl.create 16 in
  List.iter (fun b -> Hashtbl.replace top_level (id b) ()) (top_level_variables program);
  let functions =
    List.filter_map
      (fun (statement : statement) ->
        match statement with
        | Function_declaration { definition; slot = Local { binding; _ } } -> Some (binding, definition)
        | _ -> None)
      program.statements
  in
  let t = { by_function = Hashtbl.create 16; named = []; named_ids = Hashtbl.create 16; given_new_values = Hashtbl.create 8 } in
  let named = ref [] in
  let walked statements =
    let uses = { reads = Hashtbl.create 8; new_values = Hashtbl.create 4; names = [] } in
    let names = ref [] in
    let noted table binding =
      if Hashtbl.mem top_level (id binding) then begin
        if not (Hashtbl.mem uses.reads (id binding) || Hashtbl.mem uses.new_values (id binding)) then names := binding :: !names;
        Hashtbl.replace table (id binding) ();
        if not (Hashtbl.mem t.named_ids (id binding)) then begin
          Hashtbl.replace t.named_ids (id binding) ();
          named := binding :: !named
        end
      end
    in
    Local_writes.iter
      ~each:(function Tree_nodes.An_expression (Name (_, Local { binding; _ }, _)) -> noted uses.reads binding | _ -> ())
      (fun binding _ ->
        noted uses.new_values binding;
        if Hashtbl.mem top_level (id binding) then Hashtbl.replace t.given_new_values (id binding) ())
      statements;
    { uses with names = !names }
  in
  List.iter (fun (f, (definition : declared_function)) -> Hashtbl.replace t.by_function (id f) (walked definition.statements)) functions;
  Sort_comparators.iter_top_level (fun f -> ignore (walked f.statements)) program.statements;
  { t with named = List.rev !named }

let named t = t.named
let is_named t binding : bool = Hashtbl.mem t.named_ids (id binding)
let is_given_new_value t binding : bool = Hashtbl.mem t.given_new_values (id binding)

let function_uses t ~function_binding = Hashtbl.find_opt t.by_function (id function_binding)

let function_names t ~function_binding : Binding.t list = match function_uses t ~function_binding with Some u -> List.rev u.names | None -> []

let function_reads t ~function_binding binding : bool =
  match function_uses t ~function_binding with Some u -> Hashtbl.mem u.reads (id binding) | None -> false

let function_gives_new_value t ~function_binding binding : bool =
  match function_uses t ~function_binding with Some u -> Hashtbl.mem u.new_values (id binding) | None -> false
