type step = Field of string | Item

type reach = Paths of (Binding.t * step list) list | Undecided

let is_items_method key : bool =
  match key with
  | "slice" | "filter" | "concat" | "toSorted" | "toReversed" | "sort" | "reverse" | "flat" -> true
  | _ -> false

let is_fresh_method key : bool =
  match key with
  | "indexOf" | "lastIndexOf" | "findIndex" | "includes" | "some" | "every" | "has" | "delete" | "push" | "unshift" | "charCodeAt"
  | "codePointAt" | "startsWith" | "endsWith" | "localeCompare" | "join" | "toString" | "toFixed" | "charAt" | "trim" | "trimStart"
  | "trimEnd" | "toUpperCase" | "toLowerCase" | "repeat" | "padStart" | "padEnd" | "replace" | "replaceAll" | "substring" | "split"
  | "clear" | "forEach" ->
    true
  | _ -> false

let rec reached (code : Ast.expression) : reach =
  let union (parts : reach list) : reach =
    List.fold_left
      (fun so_far next ->
        match (so_far, next) with
        | Paths a, Paths b -> Paths (Long_lists.append a b)
        | _ -> Undecided)
      (Paths []) parts
  in
  let stepped (receiver : Ast.expression) step : reach =
    match reached receiver with
    | Paths found -> Paths (Long_lists.map (fun (root, steps) -> (root, Long_lists.append steps [ step ])) found)
    | Undecided -> Undecided
  in
  let elements (items : Ast.element list) = Long_lists.map (fun (item : Ast.element) -> match item with Single e | Spread (e, _) -> reached e) items in
  match code with
  | Name (_, slot, _) -> ( match Ownership_names.variable slot with Some binding -> Paths [ (binding, []) ] | None -> Paths [])
  | Member { receiver; key; _ } | Optional_member { receiver; key; _ } -> stepped receiver (Field key)
  | Index { receiver; _ } | Optional_index { receiver; _ } -> stepped receiver Item
  | Chain inner -> reached inner
  | Call { callee = Member { receiver; key = "entries" | "values" | "keys"; _ }; arguments = []; _ } -> reached receiver
  | Call { callee = Member { receiver; key; _ }; _ } when Ownership_holds.is_part_method key -> stepped receiver Item
  | Call { callee = Member { receiver; key; _ }; arguments; _ } when is_items_method key ->
    union (reached receiver :: (if key = "concat" then elements arguments else []))
  | Conditional (_, yes, no) -> union [ reached yes; reached no ]
  | Logical (_, left, right) -> union [ reached left; reached right ]
  | Array_lit (items, _) -> union (elements items)
  | Number _ | Text _ | Template _ | Boolean _ | Null | Undefined | Unary _ | Binary _ | Update _ -> Paths []
  | Call { callee = Member { receiver; key; _ } | Optional_member { receiver; key; _ }; _ }
  | Optional_call { callee = Member { receiver; key; _ } | Optional_member { receiver; key; _ }; _ } ->
    if is_fresh_method key then Paths []
    else union [ reached receiver; stepped receiver Item ]
  | Call { callee = Name _; _ } | Optional_call { callee = Name _; _ } -> Paths []
  | _ -> Undecided

let roots (code : Ast.expression) : Binding.t list =
  match reached code with
  | Undecided -> []
  | Paths paths -> List.sort_uniq Binding.compare (Long_lists.map fst paths)

let rec overlaps (a : step list) (b : step list) : bool =
  match (a, b) with
  | [], _ | _, [] -> true
  | Item :: a_rest, Item :: b_rest -> overlaps a_rest b_rest
  | Field x :: a_rest, Field y :: b_rest -> x = y && overlaps a_rest b_rest
  | _ -> false

let paths (code : Ast.expression) : (Binding.t * step list) list = match reached code with Paths found -> found | Undecided -> []

let reaches ?(item_roots = fun _ -> []) (root_binding, frozen_steps) (code : Ast.expression) extra : bool =
  List.exists
    (fun (binding, steps) ->
      (Binding.compare binding root_binding = 0 && overlaps frozen_steps (Long_lists.append steps extra))
      || List.exists (fun container -> Binding.compare container root_binding = 0) (item_roots binding))
    (paths code)

type change = { at : Lexer.source_position; done_at : int; what : string }

let called_method (callee : Ast.expression) : (Ast.expression * string * Lexer.source_position) option =
  match callee with
  | Member { receiver; key; position; _ } | Optional_member { receiver; key; position; _ } -> Some (receiver, key, position)
  | Index { receiver; key = Text key; position; _ } | Optional_index { receiver; key = Text key; position; _ } -> Some (receiver, key, position)
  | _ -> None

type judged = {
  argument_hold : Lexer.source_position -> Kava_types.hold;
  item_roots : Binding.t -> Binding.t list;
  program_method_changes : string -> bool;
  may_change_bare : callee:Ast.expression -> number:int -> bool;
}

let flow_judged (flow : Ownership_paths.flow) : judged =
  {
    argument_hold = Ownership_names.argument_hold flow.walk;
    item_roots = (fun _ -> []);
    program_method_changes = Ownership_classes.is_changing_method (Ownership_paths.classes flow.walk);
    may_change_bare =
      (fun ~callee ~number ->
        match callee with
        | Name (_, slot, _) -> (
          match Option.bind (Ownership_names.variable slot) (Ownership_paths.callee flow.walk) with
          | Some known -> (
            let typed : bool =
              match known.signed with Some shapes -> ( match List.nth_opt shapes number with Some (Some _) -> true | _ -> false) | None -> false
            in
            match List.nth_opt known.holds number with Some { hold = Shared; _ } -> not typed | _ -> false)
          | None -> false)
        | _ -> false);
  }

let through_items (judged : judged) (flow : Ownership_paths.flow) : judged =
  { judged with item_roots = (fun binding -> match Ownership_handlings.item_chain binding flow with _ :: containers -> Long_lists.map fst containers | [] -> []) }

let changes ~(frozen : Binding.t * step list) ~(judged : judged) (statements : Ast.statement list) =
  let argument_hold = judged.argument_hold in
  let found = ref [] in
  let add at done_at what = found := { at; done_at; what } :: !found in
  let stored (target : Ast.target) at (span : Ast.span) what =
    match target with
    | To_member (receiver, key) -> if reaches ~item_roots:judged.item_roots frozen receiver [ Field key ] then add at span.end_offset what
    | To_index { receiver; _ } -> if reaches ~item_roots:judged.item_roots frozen receiver [ Item ] then add at span.end_offset what
    | To_name _ -> ()
  in
  Tree_nodes.iter
    (fun node ->
      match node with
      | An_expression (Assign { target; position; span; _ }) -> stored target position span "this assignment"
      | An_expression (Update { target; position; span; _ }) -> stored target position span "this update"
      | An_expression (Call { callee; arguments; span; _ }) | An_expression (Optional_call { callee; arguments; span; _ }) ->
        (match called_method callee with
         | Some (receiver, key, position)
           when (Ownership_holds.is_changing_method key || judged.program_method_changes key) && reaches ~item_roots:judged.item_roots frozen receiver [] ->
           add position span.end_offset ("`" ^ key ^ "`")
         | _ -> ());
        List.iteri
          (fun number (argument : Ast.element) ->
            match argument with
            | Single (Name (name, slot, at)) when reaches ~item_roots:judged.item_roots frozen (Name (name, slot, at)) [] -> (
              match argument_hold at with
              | In_out -> add at span.end_offset ("`inout " ^ name ^ "`")
              | Owned -> add at span.end_offset ("`own " ^ name ^ "`")
              | Shared when judged.may_change_bare ~callee ~number ->
                add at span.end_offset (Printf.sprintf "passing `%s` to `%s`, whose parameter has no type and may change it," name (Expression_text.spelling callee))
              | Shared | Lent -> ())
            | _ -> ())
          arguments
      | _ -> ())
    statements;
  List.rev !found

let root_handed ~(root : Binding.t) ~(argument_hold : Lexer.source_position -> Kava_types.hold) (statements : Ast.statement list) =
  let found = ref None in
  let is_root (e : Ast.expression) : bool =
    match e with Name (_, slot, _) -> ( match Ownership_names.variable slot with Some b -> Binding.compare b root = 0 | None -> false) | _ -> false
  in
  let met (e : Ast.expression) how = match (e, !found) with Name (name, _, at), None when is_root e -> found := Some (at, how name) | _ -> () in
  Tree_nodes.iter
    (fun node ->
      match node with
      | A_statement (Declare (_, declarators)) -> List.iter (fun (d : Ast.declarator) -> Option.iter (fun init -> met init (Printf.sprintf "giving `%s` to a new name")) d.init) declarators
      | An_expression (Assign { target = To_name _; value; _ }) -> met value (Printf.sprintf "giving `%s` to another name")
      | An_expression (Array_lit (items, _)) -> List.iter (function Ast.Single x -> met x (Printf.sprintf "putting `%s` in an array") | Spread _ -> ()) items
      | An_expression (Object_lit (parts, _)) -> List.iter (function Ast.Field { value; _ } -> met value (Printf.sprintf "putting `%s` in a record") | Object_spread _ -> ()) parts
      | An_expression (Call { arguments; _ }) | An_expression (Optional_call { arguments; _ }) ->
        List.iter
          (fun (argument : Ast.element) ->
            match argument with
            | Single (Name (_, _, at) as x) -> (
              match argument_hold at with
              | Owned -> met x (Printf.sprintf "`own %s`")
              | In_out -> met x (Printf.sprintf "`inout %s`")
              | Shared | Lent -> ())
            | _ -> ())
          arguments
      | _ -> ())
    statements;
  !found

let rec starts (a : step list) (b : step list) : bool =
  match (a, b) with
  | [], _ -> true
  | Item :: a_rest, Item :: b_rest -> starts a_rest b_rest
  | Field x :: a_rest, Field y :: b_rest -> x = y && starts a_rest b_rest
  | _ -> false

let walked_dropped ~(walked : Binding.t * step list) (statements : Ast.statement list) =
  let root, steps = walked in
  let found = ref None in
  let met at what (receiver : Ast.expression) step =
    if !found = None
       && List.exists
            (fun (binding, receiver_steps) -> Binding.compare binding root = 0 && starts (Long_lists.append receiver_steps [ step ]) steps)
            (paths receiver)
    then found := Some (at, what)
  in
  Tree_nodes.iter
    (fun node ->
      match node with
      | An_expression (Assign { target = To_member (receiver, key); position; _ }) -> met position "this assignment" receiver (Field key)
      | An_expression (Assign { target = To_index { receiver; _ }; position; _ }) -> met position "this assignment" receiver Item
      | An_expression (Call { callee; _ }) | An_expression (Optional_call { callee; _ }) -> (
        match called_method callee with
        | Some (receiver, (("set" | "delete") as key), at) -> met at ("`" ^ key ^ "`") receiver Item
        | _ -> ())
      | _ -> ())
    statements;
  !found

let node_bytes (node : Tree_nodes.node) =
  match node with
  | An_expression (Name (name, _, at)) -> Some (at.offset, at.offset + String.length name)
  | An_expression
      ( Binary { span; _ } | Unary { span; _ } | Assign { span; _ } | Update { span; _ } | Call { span; _ } | Index { span; _ }
      | Member { span; _ } | Optional_member { span; _ } | Optional_index { span; _ } | Optional_call { span; _ } ) ->
    Some (span.start_offset, span.end_offset)
  | _ -> None

let statements_bytes statements =
  let low = ref max_int and high = ref min_int in
  Tree_nodes.iter
    (fun node ->
      match node_bytes node with
      | Some (start, stop) ->
        low := min !low start;
        high := max !high stop
      | None -> ())
    statements;
  if !low <= !high then Some (!low, !high) else None

type live_change = { change : change; item : string; used_at : Lexer.source_position }

let live_change ~(items : Binding.t list) ~changes:(met : change list) (body : Ast.statement) =
  let uses = ref [] and loops = ref [] and calls = ref [] in
  Tree_nodes.iter
    (fun node ->
      match node with
      | An_expression (Call { span; _ } | Optional_call { span; _ }) -> calls := (span.start_offset, span.end_offset) :: !calls
      | An_expression (Name (name, slot, at)) -> (
        match Ownership_names.variable slot with
        | Some binding when List.exists (fun item -> Binding.compare item binding = 0) items -> uses := (name, at) :: !uses
        | _ -> ())
      | A_statement ((While _ | For _ | For_of _) as inner) -> ( match statements_bytes [ inner ] with Some bytes -> loops := bytes :: !loops | None -> ())
      | _ -> ())
    [ body ];
  let inside (start, stop) offset : bool = start <= offset && offset < stop in
  let live_until offset = List.fold_left (fun until (start, stop) -> if start <= offset && offset < stop then max until stop else until) offset !calls in
  let after (change : change) ((_, (at : Lexer.source_position)) : string * Lexer.source_position) : bool =
    at.offset >= change.done_at || live_until at.offset > change.done_at
    || List.exists (fun bytes -> inside bytes change.at.offset && inside bytes at.offset) !loops
  in
  List.find_map
    (fun (change : change) ->
      match List.find_opt (after change) (List.rev !uses) with
      | Some (item, used_at) -> Some { change; item; used_at }
      | None -> None)
    met
