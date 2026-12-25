open Ast

type t = {
  top_functions : (int, string) Hashtbl.t;
  function_names : (int, string) Hashtbl.t;
  owned : (int, string * Binding.t) Hashtbl.t;
  lenders : (int, string) Hashtbl.t;
  changers : (int * int, string) Hashtbl.t;
  any_changer : (int, string) Hashtbl.t;
  mutable open_function : string option;
  mutable handed_inside : (Source_position.t * string * string * string) list;
}

let id binding = Binding.to_int binding

let local (slot : slot) = match slot with Local { binding; _ } -> Some binding | Unresolved | Global _ | Undeclared -> None

let rec root (code : expression) : (string * Binding.t * Source_position.t) option =
  match code with
  | Name (name, slot, at) -> Option.map (fun binding -> (name, binding, at)) (local slot)
  | Member { receiver; _ } | Index { receiver; _ } | Optional_member { receiver; _ } | Optional_index { receiver; _ } -> root receiver
  | Chain inner -> root inner
  | _ -> None

let owned_root t code = match root code with Some (name, binding, at) when Hashtbl.mem t.owned (id binding) -> Some (name, binding, at) | _ -> None

type target = Function of int | Builtin | Unnamed

let target t ~is_builtin_method (callee : expression) : target =
  match callee with
  | Name (_, Local { binding; _ }, _) when Hashtbl.mem t.function_names (id binding) -> Function (id binding)
  | Name (_, (Global _ | Undeclared | Unresolved), _) -> Builtin
  | Member { key; _ } | Optional_member { key; _ } when is_builtin_method key -> Builtin
  | Member { receiver = Name (_, (Global _ | Undeclared | Unresolved), _); _ } -> Builtin
  | _ -> Unnamed

let statements_of_expression code = [ Expression code ]

let item_containers (statements : statement list) : Binding.t -> Binding.t list =
  let direct = Hashtbl.create 16 in
  let add item containers = if containers <> [] then Hashtbl.replace direct (id item) (Long_lists.append containers (Option.value ~default:[] (Hashtbl.find_opt direct (id item)))) in
  Tree_nodes.iter
    (fun node ->
      match node with
      | Tree_nodes.A_statement (For_of loop) -> (
        match loop.pattern with Leaf (To_name (_, slot, _)) -> Option.iter (fun item -> add item (Ownership_freeze.roots loop.iterable)) (local slot) | _ -> ())
      | An_expression (Call { callee; arguments; _ }) -> let arguments = Ast.argument_elements arguments in (
        match Ownership_freeze.called_method callee with
        | Some (receiver, _, _) ->
          List.iter
            (fun (argument : element) ->
              match argument with
              | Single (Function definition) when (Ast.parameter_bindings definition.parameters) <> [] -> add (Binding.nth definition.base 0) (Ownership_freeze.roots receiver)
              | _ -> ())
            arguments
        | None -> ())
      | _ -> ())
    statements;
  fun binding ->
    let seen = Hashtbl.create 8 and found = ref [] in
    let rec up b =
      List.iter
        (fun container ->
          if not (Hashtbl.mem seen (id container)) then begin
            Hashtbl.add seen (id container) ();
            found := container :: !found;
            up container
          end)
        (Option.value ~default:[] (Hashtbl.find_opt direct (id b)))
    in
    up binding;
    List.rev !found

let changes_itself ~uses ~(judged : Ownership_freeze.judged) ~function_binding statements variable : bool =
  Global_uses.function_gives_new_value uses ~function_binding variable || Ownership_freeze.changes ~frozen:(variable, []) ~judged statements <> []

let calls statements called =
  Tree_nodes.iter (fun node -> match node with Tree_nodes.An_expression (Call { callee; _ } | Optional_call { callee; _ }) -> called callee | _ -> ()) statements

let made ~(statements : statement list) ~(uses : Global_uses.t) ~(is_owned_at : int -> bool) ~(is_builtin_method : string -> bool) ~argument_hold : t =
  let judged : Ownership_freeze.judged =
    { argument_hold = (fun (at : Source_position.t) -> argument_hold at.offset);
      item_roots = item_containers statements;
      may_change_bare = (fun ~callee:_ ~number:_ -> false) }
  in
  let t =
    { top_functions = Hashtbl.create 16; function_names = Hashtbl.create 16; owned = Hashtbl.create 16; lenders = Hashtbl.create 16;
      changers = Hashtbl.create 16; any_changer = Hashtbl.create 16; open_function = None; handed_inside = [] }
  in
  let functions = ref [] in
  List.iter
    (fun (statement : statement) ->
      match statement with
      | (Declare _ | Declare_owned _) as declaring ->
        let declarators = Ast.declarators declaring in
        List.iter
          (fun (declarator : declarator) ->
            match declarator.pattern with
            | Leaf (To_name (name, slot, at)) when is_owned_at at.offset -> Option.iter (fun b -> Hashtbl.replace t.owned (id b) (name, b)) (local slot)
            | _ -> ())
          declarators
      | Function_declaration { definition; slot } ->
        Hashtbl.replace t.top_functions definition.position.offset definition.name;
        Option.iter
          (fun b ->
            Hashtbl.replace t.function_names (id b) definition.name;
            functions := (b, definition) :: !functions)
          (local slot)
      | _ -> ())
    statements;
  let functions = List.rev !functions in
  List.iter
    (fun (function_binding, (definition : declared_function)) ->
      List.iter
        (fun variable ->
          if Hashtbl.mem t.owned (id variable) && Global_uses.function_reads uses ~function_binding variable && not (Hashtbl.mem t.lenders (id variable)) then
            Hashtbl.replace t.lenders (id variable) definition.name)
        (Global_uses.function_names uses ~function_binding))
    functions;
  List.iter
    (fun (function_binding, (definition : declared_function)) ->
      let f = id function_binding in
      List.iter
        (fun variable ->
          let v = id variable in
          if Hashtbl.mem t.owned v && changes_itself ~uses ~judged ~function_binding definition.statements variable then begin
            if not (Hashtbl.mem t.changers (f, v)) then Hashtbl.replace t.changers (f, v) definition.name;
            if not (Hashtbl.mem t.any_changer v) then Hashtbl.replace t.any_changer v definition.name
          end)
        (Global_uses.function_names uses ~function_binding))
    functions;
  let callers = Hashtbl.create 16 and unnamed = ref [] in
  List.iter
    (fun (function_binding, (definition : declared_function)) ->
      let f = id function_binding in
      calls definition.statements (fun callee ->
          match target t ~is_builtin_method callee with
          | Function g -> Hashtbl.replace callers g (f :: Option.value ~default:[] (Hashtbl.find_opt callers g))
          | Unnamed -> unnamed := f :: !unnamed
          | Builtin -> ()))
    functions;
  Hashtbl.iter
    (fun v first_changer ->
      let queue = Queue.create () in
      List.iter (fun (b, _) -> let f = id b in match Hashtbl.find_opt t.changers (f, v) with Some _ -> Queue.add f queue | None -> ()) functions;
      let reached f witness =
        if not (Hashtbl.mem t.changers (f, v)) then begin
          Hashtbl.replace t.changers (f, v) witness;
          Queue.add f queue
        end
      in
      List.iter (fun f -> reached f first_changer) !unnamed;
      while not (Queue.is_empty queue) do
        let g = Queue.pop queue in
        let witness = Hashtbl.find t.changers (g, v) in
        List.iter (fun f -> reached f witness) (Option.value ~default:[] (Hashtbl.find_opt callers g))
      done)
    (Hashtbl.copy t.any_changer);
  t

let is_loan t ~(function_at : Source_position.t) binding : bool = Hashtbl.mem t.top_functions function_at.offset && Hashtbl.mem t.owned (id binding)

let function_entered t (definition_at : Source_position.t) =
  let outer = t.open_function in
  (match Hashtbl.find_opt t.top_functions definition_at.offset with Some name -> t.open_function <- Some name | None -> ());
  outer

let function_left t outer = t.open_function <- outer

let handed_inside_noted t binding ~name ~(at : Source_position.t) ~(into : Ownership_facts.into) : bool =
  match t.open_function with
  | Some function_name when Hashtbl.mem t.owned (id binding) ->
    let how = match into with Returned -> "returned" | Captured -> "captured" | _ -> "handed over" in
    t.handed_inside <- (at, name, function_name, how) :: t.handed_inside;
    true
  | _ -> false

let reached_change t ~is_builtin_method statements v : string option =
  let found = ref None in
  calls statements (fun callee ->
      if !found = None then
        found :=
          match target t ~is_builtin_method callee with
          | Function f -> Hashtbl.find_opt t.changers (f, v)
          | Unnamed -> Hashtbl.find_opt t.any_changer v
          | Builtin -> None);
  !found

let loan_across ~what ~name ~changer =
  Printf.sprintf
    "%s lends `%s` across a call that may reach `%s`, which changes `%s` (it reads `%s` as a global loan), so the loan could read a value already freed: read `%s` by name in the function instead"
    what name changer name name name

let loans_across t ~is_builtin_method ~argument_hold statements =
  let found = ref [] in
  let loan_judged code ~what ~region =
    match owned_root t code with
    | Some (name, binding, at) -> (
      match reached_change t ~is_builtin_method region (id binding) with
      | Some changer -> found := (at, loan_across ~what:(what (Expression_text.spelling code)) ~name ~changer) :: !found
      | None -> ())
    | None -> ()
  in
  Tree_nodes.iter
    (fun node ->
      match node with
      | Tree_nodes.An_expression (Call { callee; arguments; _ } as call) -> let arguments = Ast.argument_elements arguments in
        List.iter
          (fun (argument : element) ->
            match argument with
            | Single code -> (
              match owned_root t code with
              | Some (_, _, at) -> (
                match argument_hold at.offset with
                | Kava_types.Lent -> loan_judged code ~what:(Printf.sprintf "`lent %s`") ~region:(statements_of_expression call)
                | In_out -> loan_judged code ~what:(Printf.sprintf "`inout %s`") ~region:(statements_of_expression call)
                | _ -> ())
              | None -> ())
            | Spread _ -> ())
          arguments;
        (match callee with
         | Member { receiver; _ } ->
           List.iter
             (fun (argument : element) ->
               match argument with
               | Single (Function definition) -> loan_judged receiver ~what:(Printf.sprintf "A callback over `%s`") ~region:definition.statements
               | _ -> ())
             arguments
         | _ -> ())
      | A_statement (For_of loop) -> loan_judged loop.iterable ~what:(Printf.sprintf "A for-of over `%s`") ~region:[ loop.body ]
      | _ -> ())
    statements;
  !found

let refusal t ~is_builtin_method ~argument_hold ~(handovers : Ownership_facts.handover list) statements : Refusal.t option =
  let handed =
    List.filter_map
      (fun (h : Ownership_facts.handover) ->
        match Hashtbl.find_opt t.lenders (id h.binding) with
        | Some lender ->
          let how = match h.into with Returned -> "returned" | Captured -> "captured" | _ -> "handed over" in
          Some (h.at, Printf.sprintf "`%s` is read by the top-level function `%s`, a loan for the program's whole run, so it can't be %s: lend it (`lent %s`), or build a new value from it" h.name lender how h.name)
        | None -> None)
      handovers
  in
  let inside =
    List.rev_map
      (fun (at, name, function_name, how) ->
        (at, Printf.sprintf "`%s` is read by the top-level function `%s`, a loan for the program's whole run, so it can't be %s: lend it (`lent %s`), or build a new value from it" name function_name how name))
      t.handed_inside
  in
  let across = loans_across t ~is_builtin_method ~argument_hold statements in
  let all = Long_lists.append handed (Long_lists.append inside across) in
  match List.sort (fun ((a : Source_position.t), _) ((b : Source_position.t), _) -> compare a.offset b.offset) all with
  | [] -> None
  | (at, why) :: _ -> Some { Refusal.rule = Ownership; why; position = at }

let hooks t : Ownership_paths.loan_hooks =
  { loan_of_read = is_loan t; function_entered = function_entered t; function_left = function_left t; handed_inside = handed_inside_noted t }
