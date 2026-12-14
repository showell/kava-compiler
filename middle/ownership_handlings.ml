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

type parameter = { callee : string; name : string; hold : Kava_types.hold }

let parameter ~(callee : Ast.expression) ~number (flow : Ownership_paths.flow) =
  match callee with
  | Name (_, slot, _) -> (
    match Option.bind (Ownership_names.variable slot) (Ownership_paths.callee flow.walk) with
    | Some found -> (
      match List.nth_opt found.holds number with
      | Some (held : Ownership_facts.parameter_hold) -> Some { callee = found.name; name = held.name; hold = held.hold }
      | None -> None)
    | None -> None)
  | _ -> None

let is_name (tree : Ast.expression) : bool = match tree with Name _ -> true | _ -> false

let argument_handling ~(tree : Ast.expression) ~(hold : Kava_types.hold) ~parameter ~is_log : (Ownership_names.handling, string) result =
  let written = match tree with Name (name, _, _) -> name | _ -> "the argument" in
  match (hold, parameter) with
  | In_out, Some held when held.hold <> In_out -> Error (Printf.sprintf "`%s`'s parameter `%s` is not `inout`" held.callee held.name)
  | _, Some held when held.hold = In_out && hold <> In_out ->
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
  | Owned, _ -> Ok Handed
  | Lent, _ -> Ok Lent
  | In_out, _ -> Ok Lent_for_change
  | Shared, Some held when held.hold = Lent -> Ok Lent
  | Shared, _ when is_log -> Ok Lent
  | Shared, _ -> Ok Kept

type call_names = { callee_names : (int, unit) Hashtbl.t; naming_arguments : (int, int) Hashtbl.t; arguments : Ast.element array }

(* The variables an expression names, by their ids. *)
let named_ids (code : Ast.expression) =
  let found = Hashtbl.create 8 in
  let _ : bool =
    names_met code (fun named ->
        Hashtbl.replace found (Binding.to_int named) ();
        false)
  in
  found

let call_names ~callee ~arguments =
  let naming_arguments = Hashtbl.create 8 in
  List.iter
    (fun (item : Ast.element) ->
      match item with
      | Single inner | Spread (inner, _) ->
        Hashtbl.iter
          (fun id () -> Hashtbl.replace naming_arguments id (1 + Option.value (Hashtbl.find_opt naming_arguments id) ~default:0))
          (named_ids inner))
    arguments;
  { callee_names = named_ids callee; naming_arguments; arguments = Array.of_list arguments }

let is_lent_twice (names : call_names) ~number binding : bool =
  let id = Binding.to_int binding in
  let own = match names.arguments.(number) with Single inner | Spread (inner, _) -> names_variable inner binding in
  let naming = Option.value (Hashtbl.find_opt names.naming_arguments id) ~default:0 in
  naming - (if own then 1 else 0) > 0 || Hashtbl.mem names.callee_names id
