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

let rec names_variable (code : Ast.expression) binding : bool =
  let inside inner = names_variable inner binding in
  let element_names items = List.exists (fun (item : Ast.element) -> match item with Single inner | Spread (inner, _) -> inside inner) items in
  match code with
  | Name (_, slot, _) -> (match Ownership_names.variable slot with Some named -> Binding.compare named binding = 0 | None -> false)
  | Template (_, parts, _) -> List.exists inside parts
  | Array_lit (items, _) -> element_names items
  | Unary { operand; _ } -> inside operand
  | Binary { left; right; _ } | Logical (_, left, right) -> inside left || inside right
  | Conditional (test, yes, no) -> inside test || inside yes || inside no
  | Member { receiver; _ } -> inside receiver
  | Index { receiver; key; _ } -> inside receiver || inside key
  | Call { callee; arguments; _ } -> inside callee || element_names arguments
  | Chain chain -> inside chain
  | _ -> false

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

let is_lent_twice ~callee ~arguments ~number binding : bool =
  let names inner = names_variable inner binding in
  let rec is_named_again index (items : Ast.element list) : bool =
    match items with
    | [] -> false
    | (Single inner | Spread (inner, _)) :: rest -> (index <> number && names inner) || is_named_again (index + 1) rest
  in
  is_named_again 0 arguments || names callee
