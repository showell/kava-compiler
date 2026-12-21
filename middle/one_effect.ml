open Ast

exception Inside of Lexer.source_position * string

type item = Nested of expression | Parts of expression | Statement of statement

let found (e : expression) position =
  let what = match e with Update _ -> "a step" | _ -> "an assignment" in
  raise (Inside (position, Printf.sprintf "`%s` is %s inside an expression: write it as a statement of its own, then use what it sets" (Expression_text.spelling e) what))

let effects_held (program : Ast.program) : (unit, Refusal.t) result =
  let work = Stack.create () in
  let later items = List.iter (fun item -> Stack.push item work) (List.rev items) in
  let nested xs = later (Long_lists.map (fun x -> Nested x) xs) in
  let element (e : element) = match e with Single x | Spread (x, _) -> x in
  let target_parts (t : target) = match t with To_name _ -> [] | To_member (receiver, _) -> [ receiver ] | To_index { receiver; key; _ } -> [ receiver; key ] in
  let statements ss = later (Long_lists.map (fun s -> Statement s) ss) in
  let parts (e : expression) =
    match e with
    | Number _ | Text _ | Boolean _ | Null | Undefined | Name _ -> ()
    | Template (_, xs, _) -> nested xs
    | Array_lit (items, _) -> nested (Long_lists.map element items)
    | Object_lit (fields, _) -> nested (Long_lists.map (function Field { value; _ } -> value | Object_spread (x, _) -> x) fields)
    | Unary { operand; _ } -> nested [ operand ]
    | Binary { left; right; _ } | Logical (_, left, right) | Instance_of (left, right, _, _) -> nested [ left; right ]
    | Conditional (a, b, c) -> nested [ a; b; c ]
    | Assign { target; value; _ } -> nested (Long_lists.append (target_parts target) [ value ])
    | Update { target; _ } -> nested (target_parts target)
    | Destructure (_, value, _) -> nested [ value ]
    | Member { receiver; _ } | Optional_member { receiver; _ } -> nested [ receiver ]
    | Index { receiver; key; _ } | Optional_index { receiver; key; _ } -> nested [ receiver; key ]
    | Call { callee; arguments; _ } | Optional_call { callee; arguments; _ } | New (callee, arguments, _) -> nested (callee :: Long_lists.map element arguments)
    | Chain x | Instance (_, x) -> nested [ x ]
    | Function definition -> statements definition.statements
  in
  let statement (s : statement) =
    match s with
    | Expression e -> later [ Parts e ]
    | Declare (_, declarators) -> nested (List.filter_map (fun (d : declarator) -> d.init) declarators)
    | Function_declaration { definition; _ } -> statements definition.statements
    | If (test, yes, no) -> later [ Nested test; Statement yes; Statement no ]
    | While { test; body; _ } -> later [ Nested test; Statement body ]
    | For { init; test; update; body; _ } ->
      later (Long_lists.concat_map Fun.id [ [ Statement init ]; Option.to_list (Option.map (fun t -> Nested t) test); Option.to_list (Option.map (fun u -> Parts u) update); [ Statement body ] ])
    | For_of { iterable; body; _ } -> later [ Nested iterable; Statement body ]
    | Block_statement b -> statements b.statements
    | Return e | Throw (e, _) -> nested [ e ]
    | Try { block; handler; finalizer } ->
      statements (Long_lists.concat_map Fun.id [ block.statements; (match handler with Some h -> h.body.statements | None -> []); (match finalizer with Some b -> b.statements | None -> []) ])
    | Switch { discriminant; cases; _ } ->
      later (Nested discriminant :: Long_lists.concat_map (fun (c : case) -> Long_lists.concat_map Fun.id [ Option.to_list (Option.map (fun t -> Nested t) c.test); Long_lists.map (fun s -> Statement s) c.statements ]) cases)
    | Labelled (_, inner) -> later [ Statement inner ]
    | Break _ | Continue _ | Empty -> ()
  in
  statements program.statements;
  match
    while not (Stack.is_empty work) do
      match Stack.pop work with
      | Nested ((Assign { position; _ } | Update { position; _ } | Destructure (_, _, position)) as e) -> found e position
      | Nested e | Parts e -> parts e
      | Statement s -> statement s
    done
  with
  | () -> Ok ()
  | exception Inside (position, why) -> Error { Refusal.rule = One_effect; why; position }
