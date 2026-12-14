(* What a held container lends: ownership_holds.mli says what each part
   is. Roc oracle: KavaOwnershipHolds. *)

open Ownership_paths

type reach = Item | Field of string | Got of string
type reached = { root : tracked; shape : Kava_types.shape option }
type visiting = { numbers : int list; container : container; shape : Kava_types.shape option }

let rec first_place (tree : Ast.expression) =
  match tree with
  | Name (_, _, at) | New (_, _, at) -> Some at
  | Member { receiver; _ } | Index { receiver; _ } -> first_place receiver
  | Call { callee; _ } -> first_place callee
  | _ -> None

let rec reach_start (tree : Ast.expression) =
  match tree with
  | Name (_, _, at) -> at
  | Member { receiver; _ } | Index { receiver; _ } | Optional_member { receiver; _ } | Optional_index { receiver; _ } -> reach_start receiver
  | Call { callee; _ } | Optional_call { callee; _ } -> reach_start callee
  | Chain chain -> reach_start chain
  | _ -> invalid_arg "Ownership_holds.reach_start: a held variable is reached through its name"

(* Methods that give back an item of their receiver, or a value holding its
   items: called on a held container, what they give is lent by it. *)
let is_part_method method_name : bool =
  match method_name with
  | "get" | "find" | "findLast" | "filter" | "values" | "entries" | "flat" | "toSorted" | "toReversed" | "toSpliced" | "with" -> true
  | _ -> false

(* Methods that call their first argument with the receiver's items, and
   the numbers of its parameters that are items (`reduce`'s accumulator is
   the first item when no start is given). *)
let visited_parameters method_name count =
  match method_name with
  | "forEach" | "map" | "filter" | "some" | "every" | "find" | "findIndex" | "findLast" | "findLastIndex" | "flatMap" -> Some [ 0 ]
  | "sort" | "toSorted" -> Some [ 0; 1 ]
  | "reduce" | "reduceRight" -> if count > 1 then Some [ 1 ] else Some [ 0; 1 ]
  | _ -> None

let is_value (shape : Kava_types.shape option) : bool =
  match shape with Some (Number | Whole _ | Text | Boolean | Big) -> true | _ -> false

let reached_shape (shape : Kava_types.shape option) reach : Kava_types.shape option =
  match (shape, reach) with
  | Some (Array_of item), Item -> Some item
  | Some Text, Item -> Some Text
  | Some (Record fields), Field key -> Option.map snd (List.find_opt (fun (field_name, _) -> field_name = key) fields)
  | _ -> None

let are_items_values (shape : Kava_types.shape option) : bool =
  match shape with
  | Some (Array_of item) -> is_value (Some item)
  | Some (Record fields) -> List.for_all (fun (_, field) -> is_value (Some field)) fields
  | Some _ -> true
  | None -> false

(* The held variable a name names. *)
let held_name (tree : Ast.expression) (flow : flow) =
  match tree with
  | Name (_, slot, _) -> (
    match Option.bind (Ownership_names.variable slot) (tracked flow.path) with
    | Some root when root.mode <> Plain -> Some { root; shape = root.shape }
    | _ -> None)
  | _ -> None

(* What [tree] reaches into, and how: the expression reached into. *)
let reach_link (tree : Ast.expression) =
  match tree with
  | Index { receiver; _ } | Optional_index { receiver; _ } -> Some (receiver, Item)
  | (Member { receiver; key; _ } | Optional_member { receiver; key; _ }) when key <> "length" && key <> "size" -> Some (receiver, Field key)
  | Call { callee = Member { receiver; key = method_name; _ }; _ } when is_part_method method_name -> Some (receiver, Got method_name)
  | _ -> None

(* The Roc's part_of and held_of call each other down a chain of reaches;
   here the chain is walked by a loop to its foot, a held name, and its
   type followed back up, so a chain as long as the program never deepens
   the stack. A link whose type is a value ends it: no part. *)
let part (tree : Ast.expression) (flow : flow) =
  match reach_link tree with
  | None -> None
  | Some (receiver, reach) -> (
    let rec to_foot (tree : Ast.expression) innermost_first =
      match reach_link tree with Some (receiver, reach) -> to_foot receiver (reach :: innermost_first) | None -> (tree, innermost_first)
    in
    let foot, reaches = to_foot receiver [ reach ] in
    match held_name foot flow with
    | None -> None
    | Some found ->
      let rec climb shape last reaches =
        match reaches with
        | [] -> Some ({ root = found.root; shape }, last)
        | reach :: outer ->
          let shape = reached_shape shape reach in
          if is_value shape then None else climb shape reach outer
      in
      climb found.shape reach reaches)

let held (tree : Ast.expression) (flow : flow) = match tree with Name _ -> held_name tree flow | _ -> Option.map fst (part tree flow)

let part_kept (root : tracked) reach =
  let name = root.name in
  let what, take =
    match reach with
    | Item -> (Printf.sprintf "`%s[...]`" name, Printf.sprintf "take it out (`%s.take(i)`)" name)
    | Field key -> (Printf.sprintf "`%s.%s`" name key, Printf.sprintf "hand `%s` over whole" name)
    | Got "get" -> (Printf.sprintf "`%s.get(...)`" name, Printf.sprintf "take it out (`%s.take(k)`)" name)
    | Got method_name -> (Printf.sprintf "`%s.%s(...)`" name method_name, Printf.sprintf "take each item out (`%s.take(...)`)" name)
  in
  if root.mode = Lent_parameter then Printf.sprintf "%s is lent by `%s`, which is lent, and this use would keep it: use it in place" what name
  else Printf.sprintf "%s is lent by `%s`, and this use would keep it: use it in place, or %s" what name take

let is_changing_method method_name : bool =
  match method_name with
  | "push" | "pop" | "shift" | "unshift" | "splice" | "sort" | "reverse" | "fill" | "copyWithin" | "set" | "delete" | "clear" | "add" | "take" -> true
  | _ -> false

let change_met ~receiver ~change ~at (flow : flow) =
  let place = match first_place receiver with Some place -> place | None -> at in
  match held receiver flow with
  | None -> ()
  | Some found -> (
    let name = found.root.name in
    match found.root.mode with
    | Lent_parameter ->
      Ownership_names.refuse place (Printf.sprintf "`%s` is lent, and %s would change it: lend it for change instead (`inout %s`)" name change name)
    | Part container ->
      (* A loop's or a callback's item over a lent parameter's items, the
         container found by its binding: a nested function's own container
         may share a lent parameter's name. *)
      let is_lent_container : bool = match tracked flow.path container.binding with Some { mode = Lent_parameter; _ } -> true | _ -> false in
      if is_lent_container then
        Ownership_names.refuse place
          (Printf.sprintf "`%s` is an item lent by `%s`, which is lent, and %s would change it: lend `%s` for change instead (`inout %s`)" name
             container.name change container.name container.name)
    | _ -> ())

let method_change_met (callee : Ast.expression) flow =
  match callee with
  | (Member { receiver; key; position; _ } | Optional_member { receiver; key; position; _ }) when is_changing_method key ->
    change_met ~receiver ~change:("`" ^ key ^ "`") ~at:position flow
  | _ -> ()

let take_met ~(callee : Ast.expression) ~call_at (flow : flow) =
  match callee with
  | Member { key = "take"; position = dot; _ } | Optional_member { key = "take"; position = dot; _ } -> add_take flow.walk { dot; call = call_at }
  | _ -> ()

let visiting ~(callee : Ast.expression) ~count flow =
  match callee with
  | Member { receiver; key; _ } -> (
    match (held receiver flow, visited_parameters key count) with
    | Some found, Some numbers when not (are_items_values found.shape) ->
      Some { numbers; container = { name = found.root.name; binding = found.root.binding }; shape = reached_shape found.shape Item }
    | _ -> None)
  | _ -> None
