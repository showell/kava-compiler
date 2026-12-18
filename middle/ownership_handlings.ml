(* How the code around a value handles it: ownership_handlings.mli says what
   each part is. Roc oracle: KavaOwnershipHandlings. *)

let is_self_giving_method method_name : bool =
  match method_name with
  | "slice" | "substring" | "trim" | "trimStart" | "trimEnd" | "concat" | "padStart" | "padEnd" | "replace" | "replaceAll" | "repeat"
  | "toString" | "valueOf" | "toUpperCase" | "toLowerCase" | "split" | "at" ->
    true
  | _ -> false

let is_lengthening (tree : Ast.expression) : bool = match tree with Text text -> text <> "" | Number _ -> true | _ -> false

let is_console_log (callee : Ast.expression) : bool =
  match callee with Member { receiver = Name ("console", Global _, _); key = "log"; _ } -> true | _ -> false

(* The variables an expression names, outside a function written in it, each
   given to [met] as it is met; [met] answers whether to stop. A worklist,
   so a chain as long as the program never deepens the stack. *)
let names_met (code : Ast.expression) (met : Binding.t -> bool) : bool =
  let elements items pending = List.fold_left (fun pending (item : Ast.element) -> match item with Single inner | Spread (inner, _) -> inner :: pending) pending items in
  let rec any (pending : Ast.expression list) =
    match pending with
    | [] -> false
    | code :: rest -> (
      match code with
      | Name (_, slot, _) -> (match Ownership_names.variable slot with Some named when met named -> true | _ -> any rest)
      | Template (_, parts, _) -> any (List.rev_append parts rest)
      | Array_lit (items, _) -> any (elements items rest)
      | Unary { operand; _ } -> any (operand :: rest)
      | Binary { left; right; _ } | Logical (_, left, right) -> any (left :: right :: rest)
      | Conditional (test, yes, no) -> any (test :: yes :: no :: rest)
      | Member { receiver; _ } -> any (receiver :: rest)
      | Index { receiver; key; _ } -> any (receiver :: key :: rest)
      | Call { callee; arguments; _ } -> any (callee :: elements arguments rest)
      | Chain chain -> any (chain :: rest)
      | _ -> any rest)
  in
  any [ code ]

let names_variable (code : Ast.expression) binding : bool = names_met code (fun named -> Binding.compare named binding = 0)

(* A callee's parameter: its function's name, its own name, its hold, and
   whether its type is one no call can change in place
   (Ownership_facts.is_unchanging), whose `inout` typing refuses at the
   parameter itself. *)
type parameter = { callee : string; name : string; hold : Kava_types.hold; is_unchanging : bool }

let parameter ~(callee : Ast.expression) ~number (flow : Ownership_paths.flow) =
  match callee with
  | Name (_, slot, _) -> (
    match Option.bind (Ownership_names.variable slot) (Ownership_paths.callee flow.walk) with
    | Some found -> (
      match List.nth_opt found.holds number with
      | Some (held : Ownership_facts.parameter_hold) ->
        let is_unchanging : bool = Ownership_facts.is_unchanging (Option.join (List.nth_opt found.shapes number)) in
        (* A written call of a class's constructor is `super(...)`: the
           maker's forwarding call takes its holds and is refused by none. *)
        let callee = match Class_desugaring.constructed_class found.name with Some _ -> "super" | None -> found.name in
        Some { callee; name = held.name; hold = held.hold; is_unchanging }
      | None -> None)
    | None -> None)
  | _ -> None

let is_name (tree : Ast.expression) : bool = match tree with Name _ -> true | _ -> false

let argument_handling ~(tree : Ast.expression) ~(hold : Kava_types.hold) ~parameter ~is_log ~into : (Ownership_names.handling, string) result =
  let written = match tree with Name (name, _, _) -> name | _ -> "the argument" in
  match (hold, parameter) with
  | In_out, Some held when held.hold <> In_out -> Error (Printf.sprintf "`%s`'s parameter `%s` is not `inout`" held.callee held.name)
  (* An `inout` parameter of a string or a scalar is refused at the
     parameter (Typing_hold_words), so its call is no place to ask for
     `inout`: that refusal speaks. *)
  | _, Some held when held.hold = In_out && hold <> In_out && not held.is_unchanging ->
    let lends = Printf.sprintf "`%s` lends its parameter `%s` for change" held.callee held.name in
    if is_name tree then Error (Printf.sprintf "%s: write `inout %s`" lends written)
    else
      Error
        (Printf.sprintf "%s, and `inout` lends only a variable: copy `%s` to a local, write `inout` before the local, and store it back" lends
           (Expression_text.spelling tree))
  | Shared, Some held when held.hold = Owned && is_name tree ->
    Error (Printf.sprintf "`%s` takes its parameter `%s`: hand `%s` over (`own %s`)" held.callee held.name written written)
  | Lent, Some held when held.hold = Owned ->
    Error (Printf.sprintf "`%s` takes its parameter `%s`, so a loan won't do: hand `%s` over (`own %s`)" held.callee held.name written written)
  | Owned, _ -> Ok (Handed into)
  | Lent, _ -> Ok Lent
  | In_out, _ -> Ok Lent_for_change
  | Shared, Some held when held.hold = Lent -> Ok Lent
  | Shared, _ when is_log -> Ok Lent
  | Shared, _ -> Ok Kept

(* A variable and the containers it is an item of, nearest first: a
   loop's or a callback's item names its array, and an item of an item its
   array's array (A2). *)
let item_chain binding (flow : Ownership_paths.flow) =
  let rec up binding chain =
    match Ownership_paths.tracked flow.path binding with
    | Some { mode = Part container; name; _ } -> up container.binding ((binding, name) :: chain)
    | Some { name; _ } -> List.rev ((binding, name) :: chain)
    | None -> List.rev ((binding, "") :: chain)
  in
  up binding []

type shared_root = { item : string; container : string }

let root_shared (code : Ast.expression) ~(lent : Binding.t) ~(lent_chain : (Binding.t * string) list) (flow : Ownership_paths.flow) =
  let same a b : bool = Binding.compare a b = 0 in
  let chain_name chain binding = Option.map snd (List.find_opt (fun (each, _) -> same each binding) chain) in
  let head_name chain = match chain with (_, name) :: _ -> name | [] -> "" in
  let found = ref None in
  let _ : bool =
    names_met code (fun named ->
        if not (same named lent) then begin
          let chain = item_chain named flow in
          (* [named] is an item of the argument lent, or the container the
             argument lent is an item of. *)
          match (chain_name chain lent, chain_name lent_chain named) with
          | Some container, _ -> found := Some { item = head_name chain; container }
          | None, Some container -> found := Some { item = head_name lent_chain; container }
          | None, None -> ()
        end;
        !found <> None)
  in
  !found

module Id_set = Set.Make (Int)

type call_names = { callee_ids : Id_set.t; naming_arguments : (int, int) Hashtbl.t; arguments : Ast.element array }

(* The variables an expression names, by their ids. *)
let named_ids (code : Ast.expression) =
  let found = Hashtbl.create 8 in
  let _ : bool =
    names_met code (fun named ->
        Hashtbl.replace found (Binding.to_int named) ();
        false)
  in
  found

(* [ids] and the ids [code] names. *)
let ids_added ids (code : Ast.expression) =
  let grown = ref ids in
  let _ : bool =
    names_met code (fun named ->
        grown := Id_set.add (Binding.to_int named) !grown;
        false)
  in
  !grown

let ids_named code = ids_added Id_set.empty code

let arguments_added ids arguments = List.fold_left (fun ids (item : Ast.element) -> match item with Single inner | Spread (inner, _) -> ids_added ids inner) ids arguments

(* names_met's reading of a spine node, from its child's ids: a node it
   doesn't go into names none. *)
let spine_node_ids (node : Ast.expression) ~(child_ids : unit -> Id_set.t) =
  match node with
  | Binary { right; _ } | Logical (_, _, right) -> ids_added (child_ids ()) right
  | Member _ | Chain _ -> child_ids ()
  | Index { key; _ } -> ids_added (child_ids ()) key
  | Call { callee = Optional_member _; arguments; _ } -> arguments_added Id_set.empty arguments
  | Call { arguments; _ } -> arguments_added (child_ids ()) arguments
  | Optional_member _ | Optional_index _ | Optional_call _ -> Id_set.empty
  | _ -> invalid_arg "Ownership_handlings.spine_node_ids: a spine's node is a call, a member, an index, a chain or an operator"

(* A spine call's callee's ids, from its spine child's: the callee is that
   child, or a member read of it. *)
let callee_ids (callee : Ast.expression) ~(child_ids : unit -> Id_set.t) = match callee with Optional_member _ -> Id_set.empty | _ -> child_ids ()

let call_names ~callee_ids ~arguments =
  let naming_arguments = Hashtbl.create 8 in
  List.iter
    (fun (item : Ast.element) ->
      match item with
      | Single inner | Spread (inner, _) ->
        Hashtbl.iter
          (fun id () -> Hashtbl.replace naming_arguments id (1 + Option.value (Hashtbl.find_opt naming_arguments id) ~default:0))
          (named_ids inner))
    arguments;
  { callee_ids; naming_arguments; arguments = Array.of_list arguments }

let is_lent_twice (names : call_names) ~number binding : bool =
  let id = Binding.to_int binding in
  let own = match names.arguments.(number) with Single inner | Spread (inner, _) -> names_variable inner binding in
  let naming = Option.value (Hashtbl.find_opt names.naming_arguments id) ~default:0 in
  naming - (if own then 1 else 0) > 0 || Id_set.mem id names.callee_ids
