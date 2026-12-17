(* Global loans (Steve, 2026-12-17): the rule's one home. A top-level
   function's read of a top-level owned variable is a loan for the
   program's whole run, not a capture: the variable is never spent by it,
   so two functions may read it and the top level may read, change and
   give it a new value. Everything the rule judges is here:

   - which reads are loans (Ownership_walk asks [is_loan] as it makes a
     function, and spends nothing for one);
   - which top-level functions may change each loaned variable, from the
     tree before the walk: a function changes it when it gives it a new
     value, stores into a part of it, calls a changing method on it or
     lends it for change (`inout`), or calls a function that may; a call
     this can't name (a function value, a program's method) may reach
     every function that changes it;
   - the refusals, judged after the walk, the first in written order
     ([refusal]): a loaned variable handed over, returned or captured,
     at the top level or in a function (whatever the order of the lines);
     and a loaned variable, or a part of it, lent (`lent`, `inout`, a
     for-of's item, a callback's item) across a call that may reach a
     function changing it, which would free what the loan still reads. *)

open Ast

type t = {
  top_functions : (int, string) Hashtbl.t;  (* a top-level function's name, by its definition's offset *)
  function_names : (int, string) Hashtbl.t;  (* a top-level function's name, by its binding's id *)
  owned : (int, string * Binding.t) Hashtbl.t;  (* a top-level owned variable's name and binding, by its binding's id *)
  lenders : (int, string) Hashtbl.t;  (* a loaned variable's first reader, by its id *)
  changers : (int * int, string) Hashtbl.t;  (* (function's binding id, variable's id): the function that changes it, which it reaches *)
  any_changer : (int, string) Hashtbl.t;  (* a variable some function changes: the first such function *)
  mutable open_function : string option;  (* the top-level function whose body the walk is in *)
  mutable handed_inside : (Lexer.source_position * string * string * string) list;  (* newest first: place, variable, function, how *)
}

let id binding = Binding.to_int binding

let local (slot : slot) = match slot with Local { binding; _ } -> Some binding | Unresolved | Global _ | Undeclared -> None

(* The variable a place starts from: `g` of `g[1].xs`. *)
let rec root (code : expression) : (string * Binding.t * Lexer.source_position) option =
  match code with
  | Name (name, slot, at) -> Option.map (fun binding -> (name, binding, at)) (local slot)
  | Member { receiver; _ } | Index { receiver; _ } | Optional_member { receiver; _ } | Optional_index { receiver; _ } -> root receiver
  | Chain inner -> root inner
  | _ -> None

let owned_root t code = match root code with Some (name, binding, at) when Hashtbl.mem t.owned (id binding) -> Some (name, binding, at) | _ -> None

(* A call's target: a top-level function by its binding's id, a builtin
   (nothing of the program's), or something this can't name. *)
type target = Function of int | Builtin | Unnamed

let target t ~is_builtin_method (callee : expression) : target =
  match callee with
  | Name (_, Local { binding; _ }, _) when Hashtbl.mem t.function_names (id binding) -> Function (id binding)
  | Name (_, (Global _ | Undeclared | Unresolved), _) -> Builtin
  | Member { key; _ } | Optional_member { key; _ } when is_builtin_method key -> Builtin
  | Member { receiver = Name (_, (Global _ | Undeclared | Unresolved), _); _ } -> Builtin
  | _ -> Unnamed

let statements_of_expression code = [ Expression code ]

(* The containers each variable is an item of, nearest first, at any
   depth: a for-of's item variable is an item of what its iterable may
   reach, and a callback's first parameter an item of what its method's
   receiver may reach (Ownership_freeze.roots, the one home of what an
   expression may reach), so an item of an item reaches both. *)
let item_containers (statements : statement list) : Binding.t -> Binding.t list =
  let direct = Hashtbl.create 16 in
  let add item containers = if containers <> [] then Hashtbl.replace direct (id item) (Long_lists.append containers (Option.value ~default:[] (Hashtbl.find_opt direct (id item)))) in
  Tree_nodes.iter
    (fun node ->
      match node with
      | Tree_nodes.A_statement (For_of loop) -> (
        match loop.pattern with Leaf (To_name (_, slot, _)) -> Option.iter (fun item -> add item (Ownership_freeze.roots loop.iterable)) (local slot) | _ -> ())
      | An_expression (Call { callee; arguments; _ }) -> (
        match Ownership_freeze.called_method callee with
        | Some (receiver, _, _) ->
          List.iter
            (fun (argument : element) ->
              match argument with
              | Single (Function definition) when definition.parameters.names <> [] -> add (Binding.nth definition.base 0) (Ownership_freeze.roots receiver)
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

(* Whether [statements] change the top-level owned [variable] themselves:
   a new value for its name, or any change Ownership_freeze.changes finds
   of it (a store at any depth, a changing method, an `inout` or `own`
   argument), through any route it may be reached by, its items' included. *)
let changes_itself ~(judged : Ownership_freeze.judged) statements variable : bool =
  let renamed = ref false in
  Tree_nodes.iter
    (fun node ->
      match node with
      | Tree_nodes.An_expression (Assign { target = To_name (_, Local { binding; _ }, _); _ }) when Binding.compare binding variable = 0 -> renamed := true
      | _ -> ())
    statements;
  !renamed || Ownership_freeze.changes ~frozen:(variable, []) ~judged statements <> []

(* The calls [statements] make, each given to [called]. *)
let calls statements called =
  Tree_nodes.iter (fun node -> match node with Tree_nodes.An_expression (Call { callee; _ } | Optional_call { callee; _ }) -> called callee | _ -> ()) statements

let made ~(statements : statement list) ~(is_owned_at : int -> bool) ~(is_changing : string -> bool) ~(is_builtin_method : string -> bool) ~argument_hold : t =
  let judged : Ownership_freeze.judged =
    { argument_hold = (fun (at : Lexer.source_position) -> argument_hold at.offset);
      item_roots = item_containers statements;
      program_method_changes = is_changing;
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
      | Declare (_, declarators) ->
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
            functions := (id b, definition) :: !functions)
          (local slot)
      | _ -> ())
    statements;
  let functions = List.rev !functions in
  (* The lenders: each function naming a top-level owned variable. *)
  List.iter
    (fun (_, (definition : declared_function)) ->
      Tree_nodes.iter
        (fun node ->
          match node with
          | Tree_nodes.An_expression (Name (_, Local { binding; _ }, _)) when Hashtbl.mem t.owned (id binding) && not (Hashtbl.mem t.lenders (id binding)) ->
            Hashtbl.replace t.lenders (id binding) definition.name
          | _ -> ())
        definition.statements)
    functions;
  (* Each function's own changes, then what its calls reach, to a fixed
     point: a function reaches a change when a function it calls does, or
     when it calls what this can't name and any function changes it. *)
  (* Each function's own changes, of each variable it names. *)
  List.iter
    (fun (f, (definition : declared_function)) ->
      let named = Hashtbl.create 8 in
      Tree_nodes.iter
        (fun node ->
          match node with
          | Tree_nodes.An_expression (Name (_, Local { binding; _ }, _)) when Hashtbl.mem t.owned (id binding) -> Hashtbl.replace named (id binding) binding
          | _ -> ())
        definition.statements;
      Hashtbl.iter
        (fun v variable ->
          if changes_itself ~judged definition.statements variable then begin
            if not (Hashtbl.mem t.changers (f, v)) then Hashtbl.replace t.changers (f, v) definition.name;
            if not (Hashtbl.mem t.any_changer v) then Hashtbl.replace t.any_changer v definition.name
          end)
        named)
    functions;
  (* The callers of each function, by its id, and the functions making a
     call this can't name. *)
  let callers = Hashtbl.create 16 and unnamed = ref [] in
  List.iter
    (fun (f, (definition : declared_function)) ->
      calls definition.statements (fun callee ->
          match target t ~is_builtin_method callee with
          | Function g -> Hashtbl.replace callers g (f :: Option.value ~default:[] (Hashtbl.find_opt callers g))
          | Unnamed -> unnamed := f :: !unnamed
          | Builtin -> ()))
    functions;
  (* For each changed variable, back from its changers through the callers
     (a function making an unnamed call is a caller of every changer): each
     function reached changes it, its witness the changer it reaches. *)
  Hashtbl.iter
    (fun v first_changer ->
      let queue = Queue.create () in
      List.iter (fun (f, _) -> match Hashtbl.find_opt t.changers (f, v) with Some _ -> Queue.add f queue | None -> ()) functions;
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

let is_loan t ~(function_at : Lexer.source_position) binding : bool = Hashtbl.mem t.top_functions function_at.offset && Hashtbl.mem t.owned (id binding)

let function_entered t (definition_at : Lexer.source_position) =
  let outer = t.open_function in
  (match Hashtbl.find_opt t.top_functions definition_at.offset with Some name -> t.open_function <- Some name | None -> ());
  outer

let function_left t outer = t.open_function <- outer

let handed_inside_noted t binding ~name ~(at : Lexer.source_position) ~(into : Ownership_facts.into) : bool =
  match t.open_function with
  | Some function_name when Hashtbl.mem t.owned (id binding) ->
    let how = match into with Returned -> "returned" | Captured -> "captured" | _ -> "handed over" in
    t.handed_inside <- (at, name, function_name, how) :: t.handed_inside;
    true
  | _ -> false

(* The function changing [v] that some call in [statements] may reach. *)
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

(* Each loan of a loaned variable, or of a part of it, across a call that
   may change it: (place, why). *)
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
      | Tree_nodes.An_expression (Call { callee; arguments; _ } as call) ->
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
        (* A callback given the items of a loaned variable's part. *)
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
  match List.sort (fun ((a : Lexer.source_position), _) ((b : Lexer.source_position), _) -> compare a.offset b.offset) all with
  | [] -> None
  | (at, why) :: _ -> Some { Refusal.rule = Ownership; why; position = at }

let hooks t : Ownership_paths.loan_hooks =
  { loan_of_read = is_loan t; function_entered = function_entered t; function_left = function_left t; handed_inside = handed_inside_noted t }
