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
   items: called on a held container, what they give is lent by it.
   Ownership_freeze.reached reads this list too (a call of one steps to an
   item of its receiver), beside its own is_items_method and
   is_fresh_method: is_items_method's comment says how the lists fit. *)
let is_part_method method_name : bool =
  match method_name with
  | "get" | "find" | "findLast" | "filter" | "values" | "entries" | "flat" | "toSorted" | "toReversed" | "toSpliced" | "with" -> true
  | _ -> false

(* Methods that call their first argument with the receiver's items, and
   the numbers of its parameters that are items (`reduce`'s accumulator is
   the first item when no start is given). What such a call answers is
   Ownership_freeze.reached's (its receiver's places unless the method is
   on Ownership_freeze.is_fresh_method's allow-list, as `forEach`,
   `some`, `every` and `findIndex` are). *)
let visited_parameters method_name count =
  match method_name with
  | "forEach" | "map" | "filter" | "some" | "every" | "find" | "findIndex" | "findLast" | "findLastIndex" | "flatMap" -> Some [ 0 ]
  | "sort" | "toSorted" -> Some [ 0; 1 ]
  | "reduce" | "reduceRight" -> if count > 1 then Some [ 1 ] else Some [ 0; 1 ]
  | _ -> None

let is_value (shape : Kava_types.shape option) : bool = Ownership_paths.is_value shape

(* What a method that gives a part back (is_part_method) gives, by its
   receiver's type: a Map's `get` its value, a Map's `values()` an array of
   its values, its `entries()` the Map itself (walked as `[key, value]`,
   Ownership_scopes.items_declared), an array's `find` an item. The rest give
   none, so what they reach is held as a part: typing refuses them on a typed
   receiver (an array's or a Set's `values()`, `findLast`, `toSorted` and the
   other copies), or leaves them untyped (`flat`). The first three rows
   repeat typing's own (Typing_walk.map_method, iterator_items), which this
   pass can't read: it runs before typing (Kava_program: owned, then
   ruled, then typed), and typing reads its bindings. `find` typing leaves
   unknown. *)
let got_shape (shape : Kava_types.shape) method_name : Kava_types.shape option =
  match (shape, method_name) with
  | Map_of (_, value), "get" -> Some value
  | Map_of (_, value), "values" -> Some (Array_of value)
  | Map_of _, "entries" -> Some shape
  | Array_of item, "find" -> Some item
  | _ -> None

let reached_shape (shape : Kava_types.shape option) reach : Kava_types.shape option =
  match (shape, reach) with
  | Some (Array_of item), Item -> Some item
  | Some Text, Item -> Some Text
  | Some (Record fields), Field key -> Option.map snd (List.find_opt (fun (field_name, _) -> field_name = key) fields)
  | Some shape, Got method_name -> got_shape shape method_name
  | _ -> None

let are_items_values (shape : Kava_types.shape option) : bool =
  match shape with
  | Some (Array_of item) -> is_value (Some item)
  | Some (Record fields) -> List.for_all (fun (_, field) -> is_value (Some field)) fields
  | Some (Map_of (_, value)) -> is_value (Some value)
  | Some (Set_of _ | Text | Number | Whole _ | Boolean | Big | Union _) -> true
  | Some (Instance _) | None -> false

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

(* The node a call's spine goes down to: a method's receiver (the member
   itself is read by the call, not walked), or the callee. *)
let callee_receiver (callee : Ast.expression) =
  match callee with Member { receiver; _ } | Optional_member { receiver; _ } -> receiver | _ -> callee

let spine_child (tree : Ast.expression) =
  match tree with
  | Binary { left; _ } | Logical (_, left, _) -> Some left
  | Member { receiver; _ } | Optional_member { receiver; _ } | Index { receiver; _ } | Optional_index { receiver; _ } -> Some receiver
  | Chain inner -> Some inner
  | Call { callee; _ } | Optional_call { callee; _ } -> Some (callee_receiver callee)
  | _ -> None

type reaching = { held : reached option; part : (reached * reach) option; place : Lexer.source_position option }

(* The Roc's part_of and held_of call each other down a chain of reaches;
   here each link's part is its receiver's held taken one reach further,
   so a chain's parts are found from its foot up, each once. A link whose
   type is a value ends it: no part. *)
let part_over (tree : Ast.expression) (receiver_held : reached option) =
  match (reach_link tree, receiver_held) with
  | Some (_, reach), Some found ->
    let shape = reached_shape found.shape reach in
    if is_value shape then None else Some ({ root = found.root; shape }, reach)
  | _ -> None

let reaching (tree : Ast.expression) ~(below : reaching option) (flow : flow) : reaching =
  (match (reach_link tree, below) with
   | Some _, None -> invalid_arg "Ownership_holds.reaching: a link's receiver is below it"
   | _ -> ());
  let part = part_over tree (Option.bind below (fun (child : reaching) -> child.held)) in
  let held = match tree with Name _ -> held_name tree flow | _ -> Option.map fst part in
  let place =
    match tree with
    | Name (_, _, at) | New (_, _, at) -> Some at
    | Call { callee = Optional_member _; _ } -> None
    | Member _ | Index _ | Call _ -> Option.bind below (fun (child : reaching) -> child.place)
    | _ -> None
  in
  { held; part; place }

(* One query, by the same steps: the reach links from [tree] to their foot,
   then each link's reaching from its receiver's, foot first. *)
let part (tree : Ast.expression) (flow : flow) =
  match reach_link tree with
  | None -> None
  | Some _ ->
    let rec to_foot (tree : Ast.expression) links_innermost_first =
      match reach_link tree with Some (receiver, _) -> to_foot receiver (tree :: links_innermost_first) | None -> (tree, links_innermost_first)
    in
    let foot, links_innermost_first = to_foot tree [] in
    let top =
      List.fold_left (fun below link -> reaching link ~below:(Some below) flow) (reaching foot ~below:None flow) links_innermost_first
    in
    top.part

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

(* A change in place of a held variable [held] reaches, refused at [place]. *)
let held_change_met (held : reached option) ~place ~change (flow : flow) =
  match held with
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

let change_met ~receiver ~change ~at (flow : flow) =
  let place = match first_place receiver with Some place -> place | None -> at in
  held_change_met (held receiver flow) ~place ~change flow

(* Within one expression a variable's tracked mode and shape never change
   (Ownership_names.declared makes them, only at statements and at a
   function's start), so the receiver's reaching found at the expression's
   entry holds for [flow], after the receiver is walked. *)
let method_change_met (callee : Ast.expression) ~(receiver : reaching) flow =
  match callee with
  | Member { key; position; _ } | Optional_member { key; position; _ } when is_changing_method key ->
    let place = match receiver.place with Some place -> place | None -> position in
    held_change_met receiver.held ~place ~change:("`" ^ key ^ "`") flow
  | _ -> ()

let take_met ~(callee : Ast.expression) ~call_at (flow : flow) =
  match callee with
  | Member { key = "take"; position = dot; _ } | Optional_member { key = "take"; position = dot; _ } -> add_take flow.walk { dot; call = call_at }
  | _ -> ()

let visiting ~(callee : Ast.expression) ~(receiver : reaching) ~count =
  match callee with
  | Member { key; _ } -> (
    match (receiver.held, visited_parameters key count) with
    | Some found, Some numbers when not (are_items_values found.shape) ->
      Some { numbers; container = { name = found.root.name; binding = found.root.binding }; shape = reached_shape found.shape Item }
    | _ -> None)
  | _ -> None
