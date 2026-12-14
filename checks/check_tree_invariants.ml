(* Hand-written, not generated. Gate 3's tree check, which needs no oracle:
   every input under the folders given (each file whose name ends in `.js`)
   is parsed, and the facts the front end adds for the middle
   (docs/MIDDLE_TYPES.md, "The front-end changes") must hold on its tree.

     check_tree_invariants.exe <folder>...

   The rules, for a text the parser accepts:

   - F2, function numbers: every function in the tree has a number, and
     the numbers are distinct and run 0 to n-1, n the tree's functions;
     and every function inside another has a lower number.
   - F3, operator positions: the token at each Assign's and Update's
     operator position is its operator, spelled as this check's own table
     spells it (`+=` for Combine Add, `++` for Increment, ...).
   - F1, origins: as check_origins below says.

   It prints one line, `tree invariants: <inputs> inputs (<faults> parse
   faults), <functions> functions, <operators> operators, <positions>
   positions hold`, or the first input that breaks a
   rule, with the rule, and exits 1. *)

let read path = In_channel.with_open_bin path In_channel.input_all

exception Broken of string

let broken fmt = Printf.ksprintf (fun why -> raise (Broken why)) fmt

(* Every node of a tree, once each, in written order: [on_expression] on
   each expression, [on_function_start] as each function begins (its
   parameters' defaults and body come before its [on_function]), and
   [on_function] on each function's number. *)
type visitor = {
  on_expression : Ast.expression -> unit;
  on_function_start : unit -> unit;
  on_function : Ast.function_number -> unit;
  (* Every position the tree holds, with the name bound or read there, if
     any (a Name's, a To_name's, a parameter's). *)
  on_position : string option -> Lexer.source_position -> unit;
  (* Every parameter name, beside its position given to [on_position]. *)
  on_parameter : Ast.parameter_name -> unit;
}

let rec expression (v : visitor) (e : Ast.expression) =
  v.on_expression e;
  let each = expression v in
  let at = v.on_position None in
  match e with
  | Number _ | Text _ | Boolean _ | Null | Undefined -> ()
  | Name (name, _, position) -> v.on_position (Some name) position
  (* A template's substitution places lie inside its pieces' tokens: the
     token invariants hold them. *)
  | Template (_, parts, _) -> List.iter each parts
  | Array_lit (elements, position) -> at position; List.iter (element v) elements
  | Object_lit parts -> List.iter (function Ast.Field { value; _ } -> each value | Object_spread (source, position) -> at position; each source) parts
  | Unary (_, operand, position) -> at position; each operand
  | Binary (_, left, right, position) | Instance_of (left, right, _, position) -> at position; each left; each right
  | Logical (_, left, right) -> each left; each right
  | Conditional (test, yes, no) -> each test; each yes; each no
  | Assign { target = written; value; position; operator_position; _ } -> at position; at operator_position; target v written; each value
  | Update { target = written; position; operator_position; _ } -> at position; at operator_position; target v written
  | Member (receiver, key, position) | Optional_member (receiver, key, position) -> v.on_position (Some key) position; each receiver
  | Index (receiver, key, position) | Optional_index (receiver, key, position) -> at position; each receiver; each key
  | Call (callee, arguments, position) | Optional_call (callee, arguments, position) | New (callee, arguments, position) ->
    at position; each callee; List.iter (element v) arguments
  | Chain inner -> each inner
  | Function definition -> function_shape v definition
  | Destructure (bound, value, position) -> at position; pattern v bound; each value
  | Instance (_, table) -> each table

and element v (e : Ast.element) = match e with Single inner -> expression v inner | Spread (inner, position) -> v.on_position None position; expression v inner

and target v (t : Ast.target) =
  match t with
  | To_name (name, _, position) -> v.on_position (Some name) position
  | To_member (receiver, _) -> expression v receiver
  | To_index (receiver, key) -> expression v receiver; expression v key

and pattern v (p : Ast.pattern) =
  match p with
  | Leaf t -> target v t
  | Array_pattern (items, rest) ->
    List.iter (function Ast.Hole -> () | Item item -> defaulted v item) items;
    Option.iter (pattern v) rest
  | Object_pattern (properties, rest) ->
    List.iter (fun (property : Ast.property_pattern) -> defaulted v property.value) properties;
    Option.iter (pattern v) rest

and defaulted v (d : Ast.defaulted_pattern) = pattern v d.pattern; Option.iter (expression v) d.default

and function_shape : 'name. visitor -> 'name Ast.function_shape -> unit =
 fun v f ->
  v.on_function_start ();
  v.on_position None f.position;
  List.iter (fun (parameter : Ast.parameter_name) -> v.on_position (Some parameter.name) parameter.position; v.on_parameter parameter) f.parameters.names;
  (match f.parameters.binding with
   | Plain -> ()
   | Patterned { items; rest } -> List.iter (defaulted v) items; Option.iter (pattern v) rest);
  List.iter (statement v) f.statements;
  v.on_function f.number

and statement v (s : Ast.statement) =
  let each = expression v in
  match s with
  | Expression e | Return e -> each e
  | Throw (e, position) -> v.on_position None position; each e
  | Declare (_, declarators) -> List.iter (fun (d : Ast.declarator) -> v.on_position None d.position; pattern v d.pattern; Option.iter each d.init) declarators
  | Function_declaration { definition; _ } -> function_shape v definition
  | If (test, yes, no) -> each test; statement v yes; statement v no
  | While loop -> each loop.test; statement v loop.body
  | For loop -> statement v loop.init; Option.iter each loop.test; Option.iter each loop.update; statement v loop.body
  | For_of loop -> v.on_position None loop.position; pattern v loop.pattern; each loop.iterable; statement v loop.body
  | Block_statement b -> block v b
  | Try t ->
    block v t.block;
    Option.iter
      (fun (handler : Ast.catch_clause) -> v.on_position None handler.position; Option.iter (pattern v) handler.parameter; block v handler.body)
      t.handler;
    Option.iter (block v) t.finalizer
  | Switch s -> each s.discriminant; List.iter (fun (c : Ast.case) -> Option.iter each c.test; List.iter (statement v) c.statements) s.cases
  | Labelled (_, inner) -> statement v inner
  | Break _ | Continue _ | Empty -> ()

and block v (b : Ast.block) = List.iter (statement v) b.statements

(* This check's own spellings, so a change to the parser's shows here. *)
let binary_spelling (operator : Ast.binary_operator) =
  match operator with
  | Add -> "+" | Subtract -> "-" | Multiply -> "*" | Divide -> "/" | Remainder -> "%" | Power -> "**"
  | Strict_equal -> "===" | Strict_not_equal -> "!==" | Less -> "<" | Less_or_equal -> "<=" | Greater -> ">" | Greater_or_equal -> ">="
  | Bit_and -> "&" | Bit_or -> "|" | Bit_exclusive_or -> "^" | Shift_left -> "<<" | Shift_right -> ">>" | Shift_right_unsigned -> ">>>"

let assignment_spelling (operator : Ast.assignment_operator) =
  match operator with
  | Set -> "="
  | Combine binary -> binary_spelling binary ^ "="
  | Logically And -> "&&=" | Logically Or -> "||=" | Logically Nullish -> "??="

(* F3: the token at each Assign's and Update's operator position is its
   operator. Gives how many operators were checked. *)
let check_operator_positions (tokens : Lexer.token list) (tree : Ast.program) =
  let at = Hashtbl.create 256 in
  List.iter (fun (token : Lexer.token) -> Hashtbl.replace at (token.position.line, token.position.column) token.kind) tokens;
  let checked = ref 0 in
  let expect what (place : Lexer.source_position) spelling =
    incr checked;
    match Hashtbl.find_opt at (place.line, place.column) with
    | Some (Lexer.Punct found) when found = spelling -> ()
    | _ -> broken "F3: %s's operator position %d:%d holds no `%s` token" what place.line place.column spelling
  in
  let on_expression (e : Ast.expression) =
    match e with
    | Assign { operator; operator_position; _ } -> expect "an Assign" operator_position (assignment_spelling operator)
    | Update { step; operator_position; _ } -> expect "an Update" operator_position (match step with Increment -> "++" | Decrement -> "--")
    | _ -> ()
  in
  block { on_expression; on_function_start = (fun () -> ()); on_function = (fun _ -> ()); on_position = (fun _ _ -> ()); on_parameter = ignore } tree;
  !checked

(* F2: the numbers of [tree]'s functions are distinct and run 0 to n-1.
   Gives n. *)
let check_function_numbers (tree : Ast.program) =
  let numbers = ref [] in
  (* Per function begun and not yet ended, innermost first: the numbers of
     the functions inside it so far. *)
  let open_functions = ref [] in
  let on_function_start () = open_functions := [] :: !open_functions in
  let on_function n =
    numbers := n :: !numbers;
    match !open_functions with
    | inner :: outer ->
      List.iter (fun i -> if i >= n then broken "F2: function %d lies inside function %d, whose number is not higher" i n) inner;
      open_functions := (match outer with enclosing :: rest -> (Long_lists.append (n :: inner) enclosing) :: rest | [] -> [])
    | [] -> broken "F2: a function ended that never began"
  in
  block { on_expression = (fun _ -> ()); on_function_start; on_function; on_position = (fun _ _ -> ()); on_parameter = ignore } tree;
  let sorted = List.sort compare !numbers in
  List.iteri (fun expected n -> if n <> expected then broken "F2: the function numbers, sorted, hold %d where %d belongs (%d functions)" n expected (List.length sorted)) sorted;
  List.length sorted

(* F1: where each position comes from. Every Written position starts a
   token (by its offset); a Written parameter's token is its name; a
   Desugared position sits at a `class` or a `super` token (the class
   keyword's place, or a `super.m` member's), and at no offset a Written
   position of the tree holds; and a name or member key only the
   desugaring spells (one starting with `#` or with `þ`) is Desugared, but
   for the `#construct` callee of the parser's `super(...)` call, written
   at `super`. Gives how many positions
   were checked. *)
let check_origins (tokens : Lexer.token list) (tree : Ast.program) =
  let at = Hashtbl.create 1024 in
  List.iter (fun (token : Lexer.token) -> Hashtbl.replace at token.position.offset token.kind) tokens;
  let written = Hashtbl.create 1024 and desugared = Hashtbl.create 64 in
  let checked = ref 0 in
  let on_position name (place : Lexer.source_position) =
    incr checked;
    let token = Hashtbl.find_opt at place.offset in
    let is_desugared_name = match name with Some n -> String.length n > 0 && (n.[0] = '#' || String.starts_with ~prefix:"\195\190" n) | None -> false in
    match place.origin with
    | Written ->
      Hashtbl.replace written place.offset ();
      (match token with None -> broken "F1: a Written position at %d:%d (byte %d) starts no token" place.line place.column place.offset | Some _ -> ());
      let is_super_call = token = Some (Lexer.Name "super") && String.starts_with ~prefix:"#construct " (Option.value name ~default:"") in
      if is_desugared_name && not is_super_call then
        broken "F1: the desugared name %S has a Written position, %d:%d" (Option.get name) place.line place.column
    | Desugared -> (
      Hashtbl.replace desugared place.offset (place.line, place.column);
      match token with
      | Some (Lexer.Name ("class" | "super")) -> ()
      | _ -> broken "F1: a Desugared position at %d:%d sits at no `class` or `super` token" place.line place.column)
  in
  let on_parameter (parameter : Ast.parameter_name) =
    if parameter.position.origin = Written then
      match Hashtbl.find_opt at parameter.position.offset with
      | Some (Lexer.Name found) when found = parameter.name -> ()
      | _ -> broken "F1: parameter %S's position %d:%d holds no `%s` token" parameter.name parameter.position.line parameter.position.column parameter.name
  in
  block { on_expression = (fun _ -> ()); on_function_start = (fun () -> ()); on_function = (fun _ -> ()); on_position; on_parameter } tree;
  Hashtbl.iter
    (fun offset (line, column) -> if Hashtbl.mem written offset then broken "F1: a Desugared position at %d:%d shares byte %d with a Written one" line column offset)
    desugared;
  !checked

let () =
  match Array.to_list Sys.argv with
  | _ :: (_ :: _ as folders) ->
    let all = List.concat_map Oracle_compare.inputs folders in
    let positions = ref 0 in
    let inputs, faults, functions, operators =
      List.fold_left
        (fun (inputs, faults, functions, operators) path ->
          let text = read path in
          match (Parser.unresolved_program text, Lexer.tokens text) with
          | Error _, _ -> (inputs + 1, faults + 1, functions, operators)
          | Ok _, Error _ -> (Printf.printf "tree invariants: %s parses, but its tokens fault\n" path; exit 1)
          | Ok tree, Ok tokens -> (
            match (check_function_numbers tree, check_operator_positions tokens tree, check_origins tokens tree) with
            | held, operators_held, positions_held ->
              positions := !positions + positions_held;
              (inputs + 1, faults, functions + held, operators + operators_held)
            | exception Broken why ->
              Printf.printf "tree invariants: %d inputs held; %s breaks one: %s\n" inputs path why;
              exit 1))
        (0, 0, 0, 0) all
    in
    if inputs = 0 then (print_endline "tree invariants: no inputs"; exit 1);
    if functions = 0 || operators = 0 || !positions = 0 then
      (Printf.printf "tree invariants: %d inputs, %d functions, %d operators, %d positions: a rule checked nothing\n" inputs functions operators !positions; exit 1);
    Printf.printf "tree invariants: %d inputs (%d parse faults), %d functions, %d operators, %d positions hold\n" inputs faults functions operators !positions
  | _ ->
    prerr_endline "usage: check_tree_invariants.exe <folder>...";
    exit 2
