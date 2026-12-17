(* Hand-written, not generated. The rules of gate 3's tree check (its driver is check_tree_invariants.ml), which needs no oracle:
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
   - C1, operation keys: as check_operation_keys below says.
   - F6, node spans: as check_spans below says.
   - F7, binding ids: as check_bindings below says.
   - F8, the class table: as check_classes below says.

   It prints one line, `tree invariants: <inputs> inputs (<faults> parse
   faults), <functions> functions, <operators> operators, <positions>
   positions, <keys> operation keys, <spans> spans, <bindings> bindings, <classes> classes hold`, or the first input that breaks a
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
  (* Every pattern, before its parts. *)
  on_pattern : Ast.pattern -> unit;
  (* Every statement, before its parts. *)
  on_statement : Ast.statement -> unit;
}

(* A visit's work, as steps: each does its node's own callbacks and gives
   the steps of its parts, in order; [run] does them by a loop, so a chain
   as long as the program never deepens the stack. *)
type step = Work of (unit -> step list)

let rec run (steps : step list) = match steps with [] -> () | Work work :: rest -> run (List.rev_append (List.rev (work ())) rest)

let optional_step make value = match value with Some inner -> [ make inner ] | None -> []

let rec expression (v : visitor) (e : Ast.expression) =
  Work
    (fun () ->
      v.on_expression e;
      let each = expression v in
      let at = v.on_position None in
      match e with
      | Number _ | Text _ | Boolean _ | Null | Undefined -> []
      | Name (name, _, position) -> v.on_position (Some name) position; []
      (* A template's substitution places lie inside its pieces' tokens: the
         token invariants hold them. *)
      | Template (_, parts, _) -> Long_lists.map each parts
      | Array_lit (elements, position) -> at position; Long_lists.map (element v) elements
      | Object_lit (parts, _) ->
        Long_lists.map
          (fun (part : Ast.object_part) ->
            match part with Field { value; _ } -> each value | Object_spread (source, position) -> Work (fun () -> at position; [ each source ]))
          parts
      | Unary { operand; position; _ } -> at position; [ each operand ]
      | Binary { left; right; position; _ } | Instance_of (left, right, _, position) -> at position; [ each left; each right ]
      | Logical (_, left, right) -> [ each left; each right ]
      | Conditional (test, yes, no) -> [ each test; each yes; each no ]
      | Assign { target = written; value; position; operator_position; _ } -> at position; at operator_position; [ target v written; each value ]
      | Update { target = written; position; operator_position; _ } -> at position; at operator_position; [ target v written ]
      | Member { receiver; key; position; _ } | Optional_member { receiver; key; position; _ } -> v.on_position (Some key) position; [ each receiver ]
      | Index { receiver; key; position; _ } | Optional_index { receiver; key; position; _ } -> at position; [ each receiver; each key ]
      | Call { callee; arguments; position; _ } | Optional_call { callee; arguments; position; _ } | New (callee, arguments, position) ->
        at position; each callee :: Long_lists.map (element v) arguments
      | Chain inner -> [ each inner ]
      | Function definition -> [ function_shape v definition ]
      | Destructure (bound, value, position) -> at position; [ pattern v bound; each value ]
      | Instance (_, table) -> [ each table ])

and element v (e : Ast.element) =
  match e with Single inner -> expression v inner | Spread (inner, position) -> Work (fun () -> v.on_position None position; [ expression v inner ])

and target v (t : Ast.target) =
  Work
    (fun () ->
      match t with
      | To_name (name, _, position) -> v.on_position (Some name) position; []
      | To_member (receiver, _) -> [ expression v receiver ]
      | To_index { receiver; key; _ } -> [ expression v receiver; expression v key ])

and pattern v (p : Ast.pattern) =
  Work
    (fun () ->
      v.on_pattern p;
      match p with
      | Leaf t -> [ target v t ]
      | Array_pattern (items, rest) ->
        Long_lists.append
          (Long_lists.concat_map (fun (item : Ast.array_item) -> match item with Hole -> [] | Item inner -> [ defaulted v inner ]) items)
          (optional_step (pattern v) rest)
      | Object_pattern (properties, rest) ->
        Long_lists.append (Long_lists.map (fun (property : Ast.property_pattern) -> defaulted v property.value) properties) (optional_step (pattern v) rest))

and defaulted v (d : Ast.defaulted_pattern) = Work (fun () -> pattern v d.pattern :: optional_step (expression v) d.default)

and function_shape : 'name. visitor -> 'name Ast.function_shape -> step =
 fun v f ->
  Work
    (fun () ->
      v.on_function_start ();
      v.on_position None f.position;
      List.iter (fun (parameter : Ast.parameter_name) -> v.on_position (Some parameter.name) parameter.position; v.on_parameter parameter) f.parameters.names;
      let parameters =
        match f.parameters.binding with
        | Plain -> []
        | Patterned { items; rest } -> Long_lists.append (Long_lists.map (defaulted v) items) (optional_step (pattern v) rest)
      in
      Long_lists.append parameters (Long_lists.append (Long_lists.map (statement v) f.statements) [ Work (fun () -> v.on_function f.number; []) ]))

and statement v (s : Ast.statement) =
  Work
    (fun () ->
      v.on_statement s;
      let each = expression v in
      match s with
      | Expression e | Return e -> [ each e ]
      | Throw (e, position) -> v.on_position None position; [ each e ]
      | Declare (_, declarators) ->
        Long_lists.map (fun (d : Ast.declarator) -> Work (fun () -> v.on_position None d.position; pattern v d.pattern :: optional_step each d.init)) declarators
      | Function_declaration { definition; _ } -> [ function_shape v definition ]
      | If (test, yes, no) -> [ each test; statement v yes; statement v no ]
      | While loop -> [ each loop.test; statement v loop.body ]
      | For loop -> Long_lists.append (statement v loop.init :: optional_step each loop.test) (Long_lists.append (optional_step each loop.update) [ statement v loop.body ])
      | For_of loop -> v.on_position None loop.position; [ pattern v loop.pattern; each loop.iterable; statement v loop.body ]
      | Block_statement b -> Long_lists.map (statement v) b.statements
      | Try t ->
        let handler =
          optional_step
            (fun (handler : Ast.catch_clause) ->
              Work (fun () -> v.on_position None handler.position; Long_lists.append (optional_step (fun (bound, _) -> pattern v bound) handler.bound) (Long_lists.map (statement v) handler.body.statements)))
            t.handler
        in
        let finalizer = match t.finalizer with Some final_block -> Long_lists.map (statement v) final_block.statements | None -> [] in
        Long_lists.append (Long_lists.map (statement v) t.block.statements) (Long_lists.append handler finalizer)
      | Switch s ->
        each s.discriminant
        :: Long_lists.concat_map (fun (c : Ast.case) -> Long_lists.append (optional_step each c.test) (Long_lists.map (statement v) c.statements)) s.cases
      | Labelled (_, inner) -> [ statement v inner ]
      | Break _ | Continue _ | Empty -> [])

let block v (b : Ast.block) = run (Long_lists.map (statement v) b.statements)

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
  block { on_expression; on_function_start = (fun () -> ()); on_function = (fun _ -> ()); on_position = (fun _ _ -> ()); on_parameter = ignore; on_pattern = ignore; on_statement = ignore } tree;
  !checked

(* C1's operation kinds (docs/MIDDLE_TYPES.md, "The keys"), this check's own. *)
type operation = Binary_operation | Unary_operation | Step | Call | Member_read | Index_read | Array_literal | Rest_copy

let operation_name operation =
  match operation with
  | Binary_operation -> "a binary operation" | Unary_operation -> "a unary operation" | Step -> "a step" | Call -> "a call"
  | Member_read -> "a member read" | Index_read -> "an index read" | Array_literal -> "an array literal" | Rest_copy -> "a rest copy"

(* C1: an operation's fact is keyed by (operation, offset), so no two
   Written nodes of one operation kind share an offset. Each node's key is
   its own position, as C1 places it: a compound assignment's or a step's
   read of a member or an index target at that Assign's or Update's
   position, besides its own operation. And a Desugared node is never
   keyed: no Desugared node of an operation sits at a key a Written node of
   that operation holds, so a lookup by key never meets a node the parser
   made with no text of its own (F1). Gives how many keys were held. *)
let check_operation_keys (tree : Ast.program) =
  let keys = Hashtbl.create 1024 in
  (* The Desugared nodes' would-be keys, held to [keys] once every Written
     node is keyed. *)
  let desugared = ref [] in
  let key operation (position : Lexer.source_position) =
    match position.origin with
    | Written ->
      if Hashtbl.mem keys (operation, position.offset) then
        broken "C1: two Written nodes are %s at %d:%d (byte %d)" (operation_name operation) position.line position.column position.offset
      else Hashtbl.replace keys (operation, position.offset) ()
    | Desugared -> desugared := (operation, position) :: !desugared
  in
  let target_read (aimed : Ast.target) position =
    match aimed with To_member _ -> key Member_read position | To_index _ -> key Index_read position | To_name _ -> ()
  in
  let on_expression (e : Ast.expression) =
    match e with
    | Binary { position; _ } -> key Binary_operation position
    | Unary { position; _ } -> key Unary_operation position
    | Assign { operator = Combine _; target = aimed; position; _ } -> key Binary_operation position; target_read aimed position
    | Assign { operator = Logically _; target = aimed; position; _ } -> target_read aimed position
    | Assign { operator = Set; _ } -> ()
    | Update { target = aimed; position; _ } -> key Step position; target_read aimed position
    | Call { position; _ } | Optional_call { position; _ } | New (_, _, position) -> key Call position
    | Member { position; _ } | Optional_member { position; _ } -> key Member_read position
    | Index { position; _ } | Optional_index { position; _ } -> key Index_read position
    | Array_lit (_, position) -> key Array_literal position
    | _ -> ()
  in
  let on_pattern (p : Ast.pattern) =
    match p with
    | Array_pattern (_, Some (Leaf (To_name (_, _, position)))) | Object_pattern (_, Some (Leaf (To_name (_, _, position)))) -> key Rest_copy position
    | _ -> ()
  in
  block { on_expression; on_function_start = (fun () -> ()); on_function = (fun _ -> ()); on_position = (fun _ _ -> ()); on_parameter = ignore; on_pattern; on_statement = ignore } tree;
  List.iter
    (fun (operation, (position : Lexer.source_position)) ->
      if Hashtbl.mem keys (operation, position.offset) then
        broken "F1: a Desugared node at %d:%d is %s at a C1 key, byte %d, a Written node's" position.line position.column (operation_name operation) position.offset)
    !desugared;
  Hashtbl.length keys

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
  block { on_expression = (fun _ -> ()); on_function_start; on_function; on_position = (fun _ _ -> ()); on_parameter = ignore; on_pattern = ignore; on_statement = ignore } tree;
  let sorted = List.sort compare !numbers in
  List.iteri (fun expected n -> if n <> expected then broken "F2: the function numbers, sorted, hold %d where %d belongs (%d functions)" n expected (List.length sorted)) sorted;
  List.length sorted

(* F1: where each position comes from. Every Written position starts a
   token (by its offset); a Written parameter's token is its name; a
   Desugared position sits at a `class`, a `super` or a `function` token
   (the class keyword's place, a `super.m` member's or a `super(...)`
   call's parts, or a named function expression's own name and return);
   and a name or member key only the desugaring spells (one starting with
   `#` or with `þ`) is Desugared. That no Desugared node is a C1 key is
   check_operation_keys'. Gives how many positions were checked. *)
let check_origins (tokens : Lexer.token list) (tree : Ast.program) =
  let at = Hashtbl.create 1024 in
  List.iter (fun (token : Lexer.token) -> Hashtbl.replace at token.position.offset token.kind) tokens;
  let checked = ref 0 in
  let on_position name (place : Lexer.source_position) =
    incr checked;
    let token = Hashtbl.find_opt at place.offset in
    let is_desugared_name : bool = match name with Some n -> String.length n > 0 && (n.[0] = '#' || String.starts_with ~prefix:"\195\190" n) | None -> false in
    match place.origin with
    | Written ->
      (match token with None -> broken "F1: a Written position at %d:%d (byte %d) starts no token" place.line place.column place.offset | Some _ -> ());
      if is_desugared_name then
        broken "F1: the desugared name %S has a Written position, %d:%d" (Option.get name) place.line place.column
    | Desugared -> (
      match token with
      | Some (Lexer.Name ("class" | "super" | "function")) -> ()
      | _ -> broken "F1: a Desugared position at %d:%d sits at no `class`, `super` or `function` token" place.line place.column)
  in
  let on_parameter (parameter : Ast.parameter_name) =
    if parameter.position.origin = Written then
      match Hashtbl.find_opt at parameter.position.offset with
      | Some (Lexer.Name found) when found = parameter.name -> ()
      | _ -> broken "F1: parameter %S's position %d:%d holds no `%s` token" parameter.name parameter.position.line parameter.position.column parameter.name
  in
  block { on_expression = (fun _ -> ()); on_function_start = (fun () -> ()); on_function = (fun _ -> ()); on_position; on_parameter; on_pattern = ignore; on_statement = ignore } tree;
  !checked

(* A run of tokens by their indexes, both ends counted. *)
type token_run = { first : int; last : int }

(* An expression's tokens as F6 counts a span's: [Placed] its first and
   last token's indexes, the parentheses that wrap the node itself left out
   (a Binary's left operand's own `(` is the Binary's first token);
   [Unplaced] a node no position places, a literal, an object literal, or
   a `&&`, `||`, `??` or `?:` of only such, whose tokens its parent finds
   from the token beside it; [Unwritten] a node the class desugaring
   built, or one holding such an operand, with no text to find. *)
type extent = Placed of token_run | Unplaced | Unwritten

(* The walk check_operand_extents makes, by a loop: [Evaluate] pushes an
   expression's extent once its operands' are pushed, [Combine] pops its
   operands' and pushes its own, [Drop] pops a statement's expression's,
   and [Walk_statement] and [Walk_pattern] reach the expressions under a
   statement or a pattern that are no operand. *)
type extent_work = Evaluate of Ast.expression | Combine of Ast.expression | Drop | Walk_statement of Ast.statement | Walk_pattern of Ast.pattern

(* A scan's items, in the order the scan meets them. *)
type scan_item = Scan_expression of Ast.expression | Scan_operator of string

(* The expressions an expression's extent is found from, in written order:
   the extent walk evaluates exactly these before it combines them. A
   function's body is one only when the function is a lone `return`. *)
let operands (e : Ast.expression) : Ast.expression list =
  let target_operands (t : Ast.target) = match t with To_name _ -> [] | To_member (receiver, _) -> [ receiver ] | To_index { receiver; key; _ } -> [ receiver; key ] in
  let element_values elements = Long_lists.map (fun (element : Ast.element) -> match element with Single inner | Spread (inner, _) -> inner) elements in
  match e with
  | Number _ | Text _ | Boolean _ | Null | Undefined | Name _ -> []
  | Template (_, parts, _) -> parts
  | Array_lit (elements, _) -> element_values elements
  | Object_lit (parts, _) -> Long_lists.map (fun (part : Ast.object_part) -> match part with Field { value; _ } -> value | Object_spread (source, _) -> source) parts
  | Unary { operand; _ } -> [ operand ]
  | Binary { left; right; _ } | Logical (_, left, right) | Instance_of (left, right, _, _) -> [ left; right ]
  | Conditional (test, yes, no) -> [ test; yes; no ]
  | Assign { target; value; _ } -> Long_lists.append (target_operands target) [ value ]
  | Update { target; _ } -> target_operands target
  | Member { receiver; _ } | Optional_member { receiver; _ } -> [ receiver ]
  | Index { receiver; key; _ } | Optional_index { receiver; key; _ } -> [ receiver; key ]
  | Call { callee; arguments; _ } | Optional_call { callee; arguments; _ } | New (callee, arguments, _) -> callee :: element_values arguments
  | Chain inner | Instance (_, inner) -> [ inner ]
  | Function definition -> (match definition.statements with [ Return body ] -> [ body ] | _ -> [])
  | Destructure (_, value, _) -> [ value ]

let logical_spelling (operator : Ast.logical_operator) = match operator with And -> "&&" | Or -> "||" | Nullish -> "??"

(* F6, from the operands up: every expression's extent is found from its
   operands' extents, its own positions and the tokens alone, never from a
   span, and each Written spanned node's span must be it: its first and
   last operand's, wrapping parentheses included, or its own first or
   closing token where it has one (a prefix operator, `new`, a call's `)`,
   an index's `]`, a member's key, a postfix `++`). Each operand found from
   a neighbour must lie against it: a Binary's left operand ends just
   before its operator and its right starts just after. Linear: each node
   is combined once, from its operands' extents, and each wrapping pair of
   parentheses is taken by the one node it wraps; a loop, not the stack,
   walks the tree. *)
let check_operand_extents (tokens : Lexer.token array) index_starting (tree : Ast.program) =
  let count = Array.length tokens in
  (* The bracket each bracket closes or opens (`(`, `[`, `{` and a
     template's head against `)`, `]`, `}` and its tail), -1 for any other
     token. *)
  let partner = Array.make count (-1) in
  let open_brackets = ref [] in
  Array.iteri
    (fun i (token : Lexer.token) ->
      match token.kind with
      | Punct ("(" | "[" | "{") | Template_head _ -> open_brackets := i :: !open_brackets
      | Punct (")" | "]" | "}") | Template_tail _ -> (
        match !open_brackets with
        | opened :: rest -> partner.(opened) <- i; partner.(i) <- opened; open_brackets := rest
        | [] -> ())
      | _ -> ())
    tokens;
  (* A template's head or middle token by the substitution place it holds. *)
  let token_of_place = Hashtbl.create 64 in
  Array.iteri
    (fun i (token : Lexer.token) ->
      match token.kind with Template_head (_, place) | Template_middle (_, place) -> Hashtbl.replace token_of_place place.offset i | _ -> ())
    tokens;
  let is_at i kind : bool = i >= 0 && i < count && tokens.(i).kind = kind in
  let byte i = if i >= 0 && i < count then tokens.(i).position.offset else -1 in
  let token_index what (position : Lexer.source_position) =
    match Hashtbl.find_opt index_starting position.offset with
    | Some i -> i
    | None -> broken "F6: %s at %d:%d starts no token" what position.line position.column
  in
  let bracket_partner what i =
    if i < 0 || i >= count || partner.(i) < 0 then broken "F6: %s: the token at byte %d is no bracket the tokens close" what (byte i) else partner.(i)
  in
  let expect what i kind = if not (is_at i kind) then broken "F6: %s: the token at byte %d is not the one its tree places there" what (byte i) in
  (* A Placed run grown by the parentheses that wrap exactly it, but for
     [own_paren], a `(` of the node holding it (a call's, around its lone
     argument). *)
  let rec wrapped ~own_paren (run : token_run) =
    let before = run.first - 1 in
    if before >= 0 && before <> own_paren && run.last + 1 < count && tokens.(before).kind = Punct "(" && partner.(before) = run.last + 1 then
      wrapped ~own_paren { first = before; last = run.last + 1 }
    else run
  in
  let is_literal_token (leaf : Ast.expression) i : bool =
    i >= 0 && i < count
    &&
    match (leaf, tokens.(i).kind) with
    | Number _, Number _ | Text _, Text _ | Template _, Template_whole _ -> true
    | Boolean true, Name "true" | Boolean false, Name "false" | Null, Name "null" | Undefined, Name "undefined" -> true
    | _ -> false
  in
  (* An Unplaced node's tokens, wrapping parentheses included, scanned from
     [from], its first token ([forward]) or its last: each literal one
     token, each object literal its braces, each operator its token, and
     each parenthesis opened in the scan closed in it. *)
  let unplaced_run what (e : Ast.expression) ~from ~forward : token_run =
    let step = if forward then 1 else -1 in
    let opening = Lexer.Punct (if forward then "(" else ")") and closing = Lexer.Punct (if forward then ")" else "(") in
    let brace = Lexer.Punct (if forward then "{" else "}") in
    let cursor = ref from and pending = ref [] in
    let take_leaf (leaf : Ast.expression) =
      while is_at !cursor opening do
        pending := !cursor :: !pending;
        cursor := !cursor + step
      done;
      (match leaf with
       | Object_lit _ -> expect what !cursor brace; cursor := bracket_partner what !cursor + step
       | _ -> if is_literal_token leaf !cursor then cursor := !cursor + step else broken "F6: %s: the token at byte %d is no literal its tree holds" what (byte !cursor));
      let closed = ref true in
      while !closed do
        match !pending with
        | top :: rest when is_at !cursor closing && partner.(!cursor) = top -> pending := rest; cursor := !cursor + step
        | _ -> closed := false
      done
    in
    let in_scan_order pieces = if forward then pieces else List.rev pieces in
    let rec scan items =
      match items with
      | [] -> ()
      | Scan_operator text :: rest -> expect what !cursor (Punct text); cursor := !cursor + step; scan rest
      | Scan_expression (Logical (operator, left, right)) :: rest ->
        scan (List.rev_append (List.rev (in_scan_order [ Scan_expression left; Scan_operator (logical_spelling operator); Scan_expression right ])) rest)
      | Scan_expression (Conditional (test, yes, no)) :: rest ->
        scan (List.rev_append (List.rev (in_scan_order [ Scan_expression test; Scan_operator "?"; Scan_expression yes; Scan_operator ":"; Scan_expression no ])) rest)
      | Scan_expression leaf :: rest -> take_leaf leaf; scan rest
    in
    scan [ Scan_expression e ];
    if !pending <> [] then broken "F6: %s: a parenthesis at byte %d opens around a literal and never closes" what (byte (List.hd !pending));
    if forward then { first = from; last = !cursor - 1 } else { first = !cursor + 1; last = from }
  in
  (* An operand's run, wrapping parentheses included, that must start at
     [first] or end at [last]; None for an Unwritten one. *)
  let starting_at what (e : Ast.expression) extent ~own_paren first =
    match extent with
    | Unwritten -> None
    | Unplaced -> Some (unplaced_run what e ~from:first ~forward:true)
    | Placed bare ->
      let run = wrapped ~own_paren bare in
      if run.first <> first then broken "F6: %s: an operand starts at byte %d, not at byte %d, where its tree places it" what (byte run.first) (byte first);
      Some run
  in
  let ending_at what (e : Ast.expression) extent ~own_paren last =
    match extent with
    | Unwritten -> None
    | Unplaced -> Some (unplaced_run what e ~from:last ~forward:false)
    | Placed bare ->
      let run = wrapped ~own_paren bare in
      if run.last <> last then broken "F6: %s: an operand ends at byte %d, not at byte %d, where its tree places it" what (byte run.last) (byte last);
      Some run
  in
  let placed first last = Placed { first; last } in
  let both one other make = match (one, other) with Some one, Some other -> make one other | _ -> Unwritten in
  (* A target's tokens, its own parentheses left out, found from its
     receiver's; None when the receiver has no extent of its own. *)
  (* An index's key: the tokens between its brackets exactly. *)
  let key_between what key extent ~opening ~closing =
    match starting_at what key extent ~own_paren:(-1) (opening + 1) with
    | Some run when run.last <> closing - 1 -> broken "F6: %s: its key ends at byte %d, not just before its `]`" what (byte run.last)
    | _ -> ()
  in
  (* A target's tokens, its own parentheses left out, found from its
     receiver's (its operands' first). The target's written text starts at
     [target_first] (its wrapping parentheses included) and, when known,
     ends at [target_last]: a receiver no position places (`({}).x`) is
     scanned from there, the pairs wrapping the whole target left out.
     None for an Unwritten receiver. *)
  let target_run what (t : Ast.target) (operands : Ast.expression array) (extents : extent array) ~target_first ~target_last =
    let receiver_run () =
      match extents.(0) with
      | Placed bare -> Some (wrapped ~own_paren:(-1) bare)
      | Unplaced ->
        let rec unwrapped first last =
          match last with
          | Some last when is_at first (Punct "(") && partner.(first) = last -> unwrapped (first + 1) (Some (last - 1))
          | _ -> first
        in
        Some (unplaced_run what operands.(0) ~from:(unwrapped target_first target_last) ~forward:true)
      | Unwritten -> None
    in
    match t with
    | To_name (_, _, position) -> if position.origin = Desugared then None else let i = token_index what position in Some { first = i; last = i }
    | To_member (_, key) ->
      Option.map (fun (receiver : token_run) -> expect what (receiver.last + 2) (Name key); { first = receiver.first; last = receiver.last + 2 }) (receiver_run ())
    | To_index _ ->
      Option.map
        (fun (receiver : token_run) ->
          let opening = receiver.last + 1 in
          expect what opening (Punct "[");
          let closing = bracket_partner what opening in
          key_between what operands.(1) extents.(1) ~opening ~closing;
          { first = receiver.first; last = closing })
        (receiver_run ())
  in
  (* A call's arguments: none between its brackets, or the last ending just
     before its `)` (or its trailing comma). *)
  let last_argument_held what (operands : Ast.expression array) (extents : extent array) ~opening ~closing =
    let n = Array.length operands in
    if n = 1 then (if closing <> opening + 1 then broken "F6: %s: no argument, but its `(` and `)` are bytes %d and %d" what (byte opening) (byte closing))
    else
      let last = if is_at (closing - 1) (Punct ",") then closing - 2 else closing - 1 in
      ignore (ending_at what operands.(n - 1) extents.(n - 1) ~own_paren:opening last)
  in
  (* `?:` and a logical operator: the pieces lie in order, one operator
     token between each two; a piece no position places is found from the
     one beside it. *)
  let sequence what (operands : Ast.expression array) (extents : extent array) (operators : string array) =
    let k = Array.length operands in
    if Array.exists (fun extent -> extent = Unwritten) extents then Unwritten
    else if Array.for_all (fun extent -> extent = Unplaced) extents then Unplaced
    else begin
      let runs = Array.map (fun extent -> match extent with Placed bare -> Some (wrapped ~own_paren:(-1) bare) | Unplaced | Unwritten -> None) extents in
      for i = 0 to k - 2 do
        match (runs.(i), runs.(i + 1)) with
        | Some (run : token_run), None -> runs.(i + 1) <- Some (unplaced_run what operands.(i + 1) ~from:(run.last + 2) ~forward:true)
        | _ -> ()
      done;
      for i = k - 1 downto 1 do
        match (runs.(i), runs.(i - 1)) with
        | Some (run : token_run), None -> runs.(i - 1) <- Some (unplaced_run what operands.(i - 1) ~from:(run.first - 2) ~forward:false)
        | _ -> ()
      done;
      let run i = match runs.(i) with Some run -> run | None -> invalid_arg "Tree_invariants.sequence: a piece beside a placed one is placed" in
      for i = 0 to k - 2 do
        expect what ((run i).last + 1) (Punct operators.(i));
        if (run (i + 1)).first <> (run i).last + 2 then broken "F6: %s: a piece starts at byte %d, not just after its operator" what (byte (run (i + 1)).first)
      done;
      placed (run 0).first (run (k - 1)).last
    end
  in
  (* A Written function's tokens from its position: `function`, its name if
     any, its parameters and its braced body; an arrow's parameters, `=>`
     and its body; or a method's key, parameters and body. *)
  let function_extent what position (body : (Ast.expression * extent) option) =
    let p = token_index what position in
    let parameters_close =
      if is_at p (Name "function") then begin
        let opening = if is_at (p + 1) (Punct "(") then p + 1 else p + 2 in
        expect what opening (Punct "(");
        bracket_partner what opening
      end
      else if is_at p (Punct "(") then bracket_partner what p
      else if is_at (p + 1) (Punct "=>") then p
      else if is_at (p + 1) (Punct "(") then bracket_partner what (p + 1)
      else broken "F6: %s at %d:%d starts no `function`, arrow or method" what position.line position.column
    in
    let body_first = if is_at (parameters_close + 1) (Punct "=>") then parameters_close + 2 else parameters_close + 1 in
    if is_at body_first (Punct "{") then placed p (bracket_partner what body_first)
    else
      match body with
      | Some (expression, extent) -> (match starting_at what expression extent ~own_paren:(-1) body_first with Some run -> placed p run.last | None -> Unwritten)
      | None -> broken "F6: %s at %d:%d has no body after its parameters" what position.line position.column
  in
  let where what (position : Lexer.source_position) = Printf.sprintf "%s at %d:%d" what position.line position.column in
  (* A Written spanned node's span against its extent. *)
  let held what (position : Lexer.source_position) (span : Ast.span) extent =
    match extent with
    | Placed run ->
      if tokens.(run.first).position.offset <> span.start_offset || tokens.(run.last).end_offset <> span.end_offset then
        broken "F6: %s at %d:%d spans bytes %d to %d, but its operands and tokens span %d to %d" what position.line position.column span.start_offset span.end_offset
          tokens.(run.first).position.offset tokens.(run.last).end_offset
    | Unplaced | Unwritten -> broken "F6: %s at %d:%d is Written, but no extent is found for it from its operands and tokens" what position.line position.column
  in
  let combined_extent (e : Ast.expression) (operands : Ast.expression array) (extents : extent array) : extent =
    let ending i what ~own_paren last = ending_at what operands.(i) extents.(i) ~own_paren last in
    let starting i what ~own_paren first = starting_at what operands.(i) extents.(i) ~own_paren first in
    match e with
    | Number _ | Text _ | Boolean _ | Null | Undefined -> Unplaced
    | Template (_, [], _) -> Unplaced
    | Template (_, _, place :: _) -> (
      match Hashtbl.find_opt token_of_place place.offset with
      | Some head -> placed head (bracket_partner "a template" head)
      | None -> broken "F6: a template's substitution at %d:%d lies in no template token" place.line place.column)
    | Template (_, _ :: _, []) -> broken "F6: a template has parts but no substitution places"
    | Name (_, _, position) when position.origin = Desugared -> Unwritten
    | Name (_, _, position) ->
      let i = token_index "a name" position in
      (match tokens.(i).kind with
       | Name _ -> placed i i
       | Punct "." -> placed (i - 1) (i + 1)
       | _ -> broken "F6: a name at %d:%d sits at no name and no static member's `.`" position.line position.column)
    | Array_lit (_, position) -> if position.origin = Desugared then Unwritten else let i = token_index "an array" position in placed i (bracket_partner "an array" i)
    | Object_lit (_, position) -> if position.origin = Desugared then Unwritten else let i = token_index "an object" position in placed i (bracket_partner "an object" i)
    | Function definition when definition.position.origin = Desugared -> Unwritten
    | Function definition ->
      let body = if Array.length operands = 1 then Some (operands.(0), extents.(0)) else None in
      function_extent "a function" definition.position body
    | Chain _ -> extents.(0)
    | Instance _ -> Unwritten
    | Logical (operator, _, _) -> sequence "a logical operator" operands extents [| logical_spelling operator |]
    | Conditional _ -> sequence "a conditional" operands extents [| "?"; ":" |]
    | Destructure (_, _, position) ->
      let what = where "a destructuring" position in
      let p = token_index what position in
      let closing = bracket_partner what p in
      expect what (closing + 1) (Punct "=");
      (match starting 0 what ~own_paren:(-1) (closing + 2) with Some value -> placed p value.last | None -> Unwritten)
    | New (_, _, position) ->
      let what = where "a `new`" position in
      let p = token_index what position in
      (match starting 0 what ~own_paren:(-1) (p + 1) with
       | None -> Unwritten
       | Some callee ->
         if is_at (callee.last + 1) (Punct "(") then begin
           let closing = bracket_partner what (callee.last + 1) in
           last_argument_held what operands extents ~opening:(callee.last + 1) ~closing;
           placed p closing
         end
         else if Array.length operands > 1 then broken "F6: %s has arguments but no `(` after its callee" what
         else placed p callee.last)
    | Instance_of (_, _, _, position) ->
      let what = where "an instanceof" position in
      let p = token_index what position in
      ignore (starting 1 what ~own_paren:(-1) (p + 1));
      (match ending 0 what ~own_paren:(-1) (p - 1) with Some left -> placed left.first (p + 1) | None -> Unwritten)
    (* `super.m`, desugared: its written text is `super`, `.` and the key. *)
    | Member { position; _ } when position.origin = Desugared && (match Hashtbl.find_opt index_starting position.offset with Some p -> is_at p (Name "super") && is_at (p + 1) (Punct ".") | None -> false) ->
      let p = token_index "a `super` member" position in
      placed p (p + 2)
    | Binary { position; _ } | Unary { position; _ } | Assign { position; _ } | Update { position; _ } | Member { position; _ } | Optional_member { position; _ }
    | Index { position; _ } | Optional_index { position; _ } | Call { position; _ } | Optional_call { position; _ }
      when position.origin = Desugared ->
      Unwritten
    | Binary { position; span; _ } ->
      let what = where "a Binary" position in
      let p = token_index what position in
      let extent = both (ending 0 what ~own_paren:(-1) (p - 1)) (starting 1 what ~own_paren:(-1) (p + 1)) (fun left right -> placed left.first right.last) in
      held "a Binary" position span extent;
      extent
    | Unary { position; span; _ } ->
      let what = where "a Unary" position in
      let p = token_index what position in
      let extent = match starting 0 what ~own_paren:(-1) (p + 1) with Some operand -> placed p operand.last | None -> Unwritten in
      held "a Unary" position span extent;
      extent
    | Assign { target; position; operator_position; span; _ } ->
      let what = where "an Assign" position in
      let o = token_index what operator_position in
      let value = Array.length operands - 1 in
      let extent =
        match (target_run what target operands extents ~target_first:(token_index what position) ~target_last:(Some (o - 1)), starting value what ~own_paren:(-1) (o + 1)) with
        | Some bare, Some value ->
          let run = wrapped ~own_paren:(-1) bare in
          if run.first <> token_index what position || run.last <> o - 1 then broken "F6: %s: its target is bytes %d to %d, not its position to its operator" what (byte run.first) (byte run.last);
          placed run.first value.last
        | _ -> Unwritten
      in
      held "an Assign" position span extent;
      extent
    | Update { target; fixity; position; operator_position; span; _ } ->
      let what = where "an Update" position in
      let o = token_index what operator_position in
      let extent =
        let target_first, target_last = match fixity with Prefix -> (o + 1, None) | Postfix -> (token_index what position, Some (o - 1)) in
        match target_run what target operands extents ~target_first ~target_last with
        | None -> Unwritten
        | Some bare -> (
          let run = wrapped ~own_paren:(-1) bare in
          match fixity with
          | Prefix -> if run.first <> o + 1 then broken "F6: %s: its target starts at byte %d, not just after its operator" what (byte run.first); placed o run.last
          | Postfix ->
            if run.last <> o - 1 || run.first <> token_index what position then broken "F6: %s: its target is bytes %d to %d, not its position to its operator" what (byte run.first) (byte run.last);
            placed run.first o)
      in
      held "an Update" position span extent;
      extent
    | Member { key; position; span; _ } | Optional_member { key; position; span; _ } ->
      let what = where "a Member" position in
      let p = token_index what position in
      expect what (p + 1) (Name key);
      let extent = match ending 0 what ~own_paren:(-1) (p - 1) with Some receiver -> placed receiver.first (p + 1) | None -> Unwritten in
      held "a Member" position span extent;
      extent
    | Index { position; span; _ } | Optional_index { position; span; _ } ->
      let what = where "an Index" position in
      let p = token_index what position in
      let opening = if is_at p (Punct "?.") then p + 1 else p in
      expect what opening (Punct "[");
      let closing = bracket_partner what opening in
      key_between what operands.(1) extents.(1) ~opening ~closing;
      let extent = match ending 0 what ~own_paren:(-1) (p - 1) with Some receiver -> placed receiver.first closing | None -> Unwritten in
      held "an Index" position span extent;
      extent
    | Call { position; span; _ } | Optional_call { position; span; _ } ->
      let what = where "a Call" position in
      let p = token_index what position in
      let extent =
        match tokens.(p).kind with
        | Name "function" -> function_extent what position None
        | Name "new" -> (
          match starting 0 what ~own_paren:(-1) (p + 1) with
          | None -> Unwritten
          | Some callee ->
            if is_at (callee.last + 1) (Punct "(") then begin
              let closing = bracket_partner what (callee.last + 1) in
              last_argument_held what operands extents ~opening:(callee.last + 1) ~closing;
              placed p closing
            end
            else if Array.length operands > 1 then broken "F6: %s has arguments but no `(` after its class" what
            else placed p callee.last)
        | Name "super" ->
          let closing = bracket_partner what (p + 1) in
          last_argument_held what operands extents ~opening:(p + 1) ~closing;
          placed p closing
        | Punct ("(" | "?.") ->
          let opening = if is_at p (Punct "?.") then p + 1 else p in
          expect what opening (Punct "(");
          let closing = bracket_partner what opening in
          last_argument_held what operands extents ~opening ~closing;
          (match ending 0 what ~own_paren:(-1) (p - 1) with Some callee -> placed callee.first closing | None -> Unwritten)
        | _ -> broken "F6: %s sits at no `(`, `?.`, `new`, `super` or `function`" what
      in
      held "a Call" position span extent;
      extent
  in
  let values = ref [] in
  let pending = ref [] in
  let schedule items = pending := List.rev_append (List.rev items) !pending in
  let root e = [ Evaluate e; Drop ] in
  let defaulted_work (d : Ast.defaulted_pattern) = Walk_pattern d.pattern :: (match d.default with Some e -> root e | None -> []) in
  let rest_work rest = match rest with Some inner -> [ Walk_pattern inner ] | None -> [] in
  let function_walks : 'name. 'name Ast.function_shape -> body_is_operand:bool -> extent_work list =
   fun f ~body_is_operand ->
    let parameters = match f.parameters.binding with Plain -> [] | Patterned { items; rest } -> Long_lists.append (Long_lists.concat_map defaulted_work items) (rest_work rest) in
    if body_is_operand then parameters else Long_lists.append parameters (Long_lists.map (fun s -> Walk_statement s) f.statements)
  in
  let statement_work (s : Ast.statement) : extent_work list =
    match s with
    | Expression e | Return e | Throw (e, _) -> root e
    | Declare (_, declarators) ->
      Long_lists.concat_map (fun (d : Ast.declarator) -> Walk_pattern d.pattern :: (match d.init with Some e -> root e | None -> [])) declarators
    | Function_declaration { definition; _ } -> function_walks definition ~body_is_operand:false
    | If (test, yes, no) -> Long_lists.append (root test) [ Walk_statement yes; Walk_statement no ]
    | While loop -> Long_lists.append (root loop.test) [ Walk_statement loop.body ]
    | For loop ->
      Walk_statement loop.init
      :: Long_lists.append (match loop.test with Some e -> root e | None -> []) (Long_lists.append (match loop.update with Some e -> root e | None -> []) [ Walk_statement loop.body ])
    | For_of loop -> Walk_pattern loop.pattern :: Long_lists.append (root loop.iterable) [ Walk_statement loop.body ]
    | Block_statement b -> Long_lists.map (fun s -> Walk_statement s) b.statements
    | Try t ->
      let handler =
        match t.handler with
        | Some handler -> Long_lists.append (match handler.bound with Some (p, _) -> [ Walk_pattern p ] | None -> []) (Long_lists.map (fun s -> Walk_statement s) handler.body.statements)
        | None -> []
      in
      let finalizer = match t.finalizer with Some final_block -> Long_lists.map (fun s -> Walk_statement s) final_block.statements | None -> [] in
      Long_lists.append (Long_lists.map (fun s -> Walk_statement s) t.block.statements) (Long_lists.append handler finalizer)
    | Switch switched ->
      Long_lists.append (root switched.discriminant)
        (Long_lists.concat_map (fun (c : Ast.case) -> Long_lists.append (match c.test with Some e -> root e | None -> []) (Long_lists.map (fun s -> Walk_statement s) c.statements)) switched.cases)
    | Labelled (_, inner) -> [ Walk_statement inner ]
    | Break _ | Continue _ | Empty -> []
  in
  let pattern_work (p : Ast.pattern) : extent_work list =
    match p with
    | Leaf (To_name _) -> []
    | Leaf (To_member (receiver, _)) -> root receiver
    | Leaf (To_index { receiver; key; _ }) -> Long_lists.append (root receiver) (root key)
    | Array_pattern (items, rest) ->
      Long_lists.append (Long_lists.concat_map (fun (item : Ast.array_item) -> match item with Hole -> [] | Item d -> defaulted_work d) items) (rest_work rest)
    | Object_pattern (properties, rest) -> Long_lists.append (Long_lists.concat_map (fun (property : Ast.property_pattern) -> defaulted_work property.value) properties) (rest_work rest)
  in
  let evaluate_work (e : Ast.expression) : extent_work list =
    let side =
      match e with
      | Function definition -> function_walks definition ~body_is_operand:(match definition.statements with [ Return _ ] -> true | _ -> false)
      | Destructure (bound, _, _) -> [ Walk_pattern bound ]
      | _ -> []
    in
    Long_lists.append (Long_lists.map (fun operand -> Evaluate operand) (operands e)) (Long_lists.append side [ Combine e ])
  in
  schedule (Long_lists.map (fun s -> Walk_statement s) tree.statements);
  while !pending <> [] do
    match !pending with
    | [] -> ()
    | work :: rest -> (
      pending := rest;
      match work with
      | Evaluate e -> schedule (evaluate_work e)
      | Walk_statement s -> schedule (statement_work s)
      | Walk_pattern p -> schedule (pattern_work p)
      | Drop -> (match !values with _ :: below -> values := below | [] -> invalid_arg "Tree_invariants.check_operand_extents: a Drop with no value")
      | Combine e ->
        let operands = Array.of_list (operands e) in
        let extents = Array.make (Array.length operands) Unwritten in
        for i = Array.length operands - 1 downto 0 do
          match !values with
          | extent :: below -> extents.(i) <- extent; values := below
          | [] -> invalid_arg "Tree_invariants.check_operand_extents: an operand's extent is missing"
        done;
        values := combined_extent e operands extents :: !values)
  done

(* F6: the spans of the ten nodes a trap may wrap. A Written node's span
   starts at a token's first byte and ends at a token's end, its own
   position inside it; the tokens between hold their brackets balanced
   (`(`, `[`, `{` and a template's head against `)`, `]`, `}` and its
   tail); a call's or an index's last token is its `)` or `]` (a named
   function expression's wrapper call, its function's `}`; `new C` of a
   class, any), a member's
   its key, a postfix update's its `++` or `--`; and no two spans of the
   tree cross (each pair is nested or apart). A Written node's span is
   besides the extent check_operand_extents finds for it from its operands
   and the tokens alone. A Desugared node's span is its position's token
   (the class keyword, or `super`) exactly. Gives how many spans were
   checked. *)
let check_spans (tokens : Lexer.token list) (tree : Ast.program) =
  let tokens = Array.of_list tokens in
  let index_starting = Hashtbl.create 1024 and index_ending = Hashtbl.create 1024 in
  Array.iteri
    (fun i (token : Lexer.token) ->
      Hashtbl.replace index_starting token.position.offset i;
      Hashtbl.replace index_ending token.end_offset i)
    tokens;
  (* The bracket depth after each token, [depths.(i + 1)] after token i
     ([depths.(0)] is 0), and a table of the shallowest index over each
     power-of-two run of them, so a span's brackets are checked in
     constant time, not by a walk of its tokens. *)
  let count = Array.length tokens in
  let depths = Array.make (count + 1) 0 in
  Array.iteri
    (fun i (token : Lexer.token) ->
      let step = match token.kind with Punct ("(" | "[" | "{") | Template_head _ -> 1 | Punct (")" | "]" | "}") | Template_tail _ -> -1 | _ -> 0 in
      depths.(i + 1) <- depths.(i) + step)
    tokens;
  let shallower a b = if depths.(b) < depths.(a) then b else a in
  let levels = ref [ Array.init (count + 1) Fun.id ] and width = ref 1 in
  while 2 * !width <= count + 1 do
    let below = List.hd !levels in
    let half = !width in
    levels := Array.init (count + 2 - (2 * half)) (fun i -> shallower below.(i) below.(i + half)) :: !levels;
    width := 2 * half
  done;
  let levels = Array.of_list (List.rev !levels) in
  (* The index of the shallowest depth from [first] to [last], both counted
     in [depths]. *)
  let shallowest first last =
    let rec level k = if 1 lsl (k + 1) <= last - first + 1 then level (k + 1) else k in
    let k = level 0 in
    shallower levels.(k).(first) levels.(k).(last + 1 - (1 lsl k))
  in
  let spans = ref [] in
  let check what (position : Lexer.source_position) (span : Ast.span) (last : Lexer.token_kind -> bool) =
    spans := (span.start_offset, span.end_offset, what) :: !spans;
    let first = Hashtbl.find_opt index_starting span.start_offset and final = Hashtbl.find_opt index_ending span.end_offset in
    match (first, final) with
    | None, _ -> broken "F6: %s at %d:%d starts at byte %d, which starts no token" what position.line position.column span.start_offset
    | _, None -> broken "F6: %s at %d:%d ends at byte %d, which ends no token" what position.line position.column span.end_offset
    | Some first, Some final -> (
      match position.origin with
      | Desugared ->
        if first <> final || tokens.(first).position.offset <> position.offset then
          broken "F6: the desugared %s at %d:%d spans bytes %d to %d, not its token's" what position.line position.column span.start_offset span.end_offset
      | Written ->
        if not (span.start_offset <= position.offset && position.offset < span.end_offset) then
          broken "F6: %s at %d:%d (byte %d) lies outside its span, bytes %d to %d" what position.line position.column position.offset span.start_offset span.end_offset;
        if not (last tokens.(final).kind) then broken "F6: %s at %d:%d ends at a token it can't end at" what position.line position.column;
        let entry = depths.(first) in
        let lowest = shallowest (first + 1) (final + 1) in
        if depths.(lowest) < entry then
          broken "F6: %s at %d:%d closes a bracket it never opened, at byte %d" what position.line position.column tokens.(lowest - 1).position.offset;
        if depths.(final + 1) <> entry then broken "F6: %s at %d:%d leaves %d brackets open" what position.line position.column (depths.(final + 1) - entry))
  in
  let any _ = true in
  let closes text (kind : Lexer.token_kind) = kind = Punct text in
  let named key (kind : Lexer.token_kind) = kind = Name key in
  let on_expression (e : Ast.expression) =
    match e with
    | Binary { position; span; _ } -> check "a Binary" position span any
    | Unary { position; span; _ } -> check "a Unary" position span any
    | Assign { position; span; _ } -> check "an Assign" position span any
    | Update { fixity = Prefix; position; span; _ } -> check "an Update" position span any
    | Update { fixity = Postfix; position; span; _ } -> check "an Update" position span (fun kind -> kind = Punct "++" || kind = Punct "--")
    (* A named function expression's wrapper ends at the function's `}`. *)
    | Call { callee = Function _; arguments = []; position; span } -> check "a named function's wrapper" position span (closes "}")
    (* `new C` of a class is a Call at `new`, its `()` optional. *)
    | Call { position; span; _ } when (match Hashtbl.find_opt index_starting position.offset with Some i -> tokens.(i).kind = Name "new" | None -> false) ->
      check "a class's `new`" position span any
    | Call { position; span; _ } | Optional_call { position; span; _ } -> check "a Call" position span (closes ")")
    | Index { position; span; _ } | Optional_index { position; span; _ } -> check "an Index" position span (closes "]")
    | Member { key; position; span; _ } | Optional_member { key; position; span; _ } -> check "a Member" position span (named key)
    | _ -> ()
  in
  block { on_expression; on_function_start = (fun () -> ()); on_function = (fun _ -> ()); on_position = (fun _ _ -> ()); on_parameter = ignore; on_pattern = ignore; on_statement = ignore } tree;
  (* No two cross: by start, the longer first, each must lie inside the
     innermost span still open at its start. The open spans are a stack,
     each inside the one below, so the closed ones leave from its top. *)
  let sorted = List.sort (fun (s1, e1, _) (s2, e2, _) -> if s1 <> s2 then compare s1 s2 else compare e2 e1) !spans in
  let rec closed_dropped open_spans start = match open_spans with (_, open_stop) :: below when open_stop <= start -> closed_dropped below start | _ -> open_spans in
  let _ =
    List.fold_left
      (fun open_spans (start, stop, what) ->
        let open_spans = closed_dropped open_spans start in
        (match open_spans with
         | (open_start, open_stop) :: _ when stop > open_stop ->
           broken "F6: %s spanning bytes %d to %d crosses a span of bytes %d to %d" what start stop open_start open_stop
         | _ -> ());
        (start, stop) :: open_spans)
      [] sorted
  in
  check_operand_extents tokens index_starting tree;
  List.length sorted

(* F7: binding ids. A scope stack of this check's own, beside Resolve's
   and sharing nothing with it, walks the resolved tree: each scope it
   opens gets a serial, and a declaration or a Local slot names a place,
   (serial, index). The places and the binding ids must partition the
   declarations and slots alike: one binding per place and one place per
   binding. Besides, every id is below the program's binding_count; a
   scope opened has a minted base (a node that opens none has no base, by
   its type); a catch clause's scope holds its pattern's names; a slot's index names its own name in the scope
   [hops] out; and nothing is left Unresolved. Gives the bindings held.
   The scopes are the language's: a block's or a switch's cases' when they
   declare a name, a function's locals, a for loop's names, a for-of's
   (its iterable read outside), and a catch clause's when it binds. *)
type opened_scope = { serial : int; names : string array }

let check_bindings (resolved : Resolve.resolved_program) =
  let count = resolved.binding_count in
  let binding_at_place = Hashtbl.create 256 and place_of_binding = Hashtbl.create 256 in
  let next_serial = ref 0 in
  let pair ((serial, index) as place) (binding : Binding.t) what =
    let id = Binding.to_int binding in
    if id < 0 || id >= count then broken "F7: %s has binding %d, not in 0 to %d, the program's count" what id count;
    (match Hashtbl.find_opt binding_at_place place with
     | Some held when held <> id -> broken "F7: %s is scope %d's index %d, whose binding is %d, but it has %d" what serial index held id
     | Some _ -> ()
     | None -> Hashtbl.replace binding_at_place place id);
    match Hashtbl.find_opt place_of_binding id with
    | Some (other_serial, other_index) when (other_serial, other_index) <> place ->
      broken "F7: binding %d is scope %d's index %d and %s, scope %d's index %d" id other_serial other_index what serial index
    | Some _ -> ()
    | None -> Hashtbl.replace place_of_binding id place
  in
  let is_unminted (base : Binding.t) : bool = Binding.compare base Binding.unminted = 0 in
  let open_scope stack names (base : Binding.t) what =
    if is_unminted base then broken "F7: %s opens a scope, but its base is unminted" what;
    let serial = !next_serial in
    incr next_serial;
    let seen = Hashtbl.create 8 in
    List.iteri
      (fun index name ->
        if not (Hashtbl.mem seen name) then begin
          Hashtbl.replace seen name ();
          pair (serial, index) (Binding.nth base index) (Printf.sprintf "the declaration of `%s`" name)
        end)
      names;
    { serial; names = Array.of_list names } :: stack
  in
  let open_if stack (scope : Ast.scope option) what = match scope with Some declared -> open_scope stack declared.names declared.base what | None -> stack in
  let slot stack name (s : Ast.slot) =
    match s with
    | Local { hops; index; binding } -> (
      match List.nth_opt stack hops with
      | None -> broken "F7: `%s` is %d scopes out, but %d are open" name hops (List.length stack)
      | Some scope ->
        if index >= Array.length scope.names || scope.names.(index) <> name then
          broken "F7: `%s` is index %d of the scope %d out, which holds no `%s` there" name index hops name;
        pair (scope.serial, index) binding (Printf.sprintf "a use of `%s`" name))
    | Unresolved -> broken "F7: `%s` is left Unresolved" name
    | Global _ | Undeclared -> ()
  in
  let rec expression stack (e : Ast.expression) =
    Work
      (fun () ->
        let each = expression stack in
        match e with
        | Number _ | Text _ | Boolean _ | Null | Undefined -> []
        | Name (name, s, _) -> slot stack name s; []
        | Template (_, parts, _) -> Long_lists.map each parts
        | Array_lit (elements, _) -> Long_lists.map (element stack) elements
        | Object_lit (parts, _) -> Long_lists.map (fun (part : Ast.object_part) -> match part with Field { value; _ } -> each value | Object_spread (source, _) -> each source) parts
        | Unary { operand; _ } -> [ each operand ]
        | Binary { left; right; _ } | Logical (_, left, right) | Instance_of (left, right, _, _) -> [ each left; each right ]
        | Conditional (test, yes, no) -> [ each test; each yes; each no ]
        | Assign { target = written; value; _ } -> [ target stack written; each value ]
        | Update { target = written; _ } -> [ target stack written ]
        | Member { receiver; _ } | Optional_member { receiver; _ } -> [ each receiver ]
        | Index { receiver; key; _ } | Optional_index { receiver; key; _ } -> [ each receiver; each key ]
        | Call { callee; arguments; _ } | Optional_call { callee; arguments; _ } | New (callee, arguments, _) -> each callee :: Long_lists.map (element stack) arguments
        | Chain inner | Instance (_, inner) -> [ each inner ]
        | Function definition -> [ function_shape stack definition ]
        | Destructure (bound, value, _) -> [ pattern stack bound; each value ])
  and element stack (e : Ast.element) = match e with Single inner | Spread (inner, _) -> expression stack inner
  and target stack (t : Ast.target) =
    Work
      (fun () ->
        match t with
        | To_name (name, s, _) -> slot stack name s; []
        | To_member (receiver, _) -> [ expression stack receiver ]
        | To_index { receiver; key; _ } -> [ expression stack receiver; expression stack key ])
  and pattern stack (p : Ast.pattern) =
    Work
      (fun () ->
        match p with
        | Leaf t -> [ target stack t ]
        | Array_pattern (items, rest) ->
          Long_lists.append
            (Long_lists.concat_map (fun (item : Ast.array_item) -> match item with Hole -> [] | Item inner -> [ defaulted stack inner ]) items)
            (optional_step (pattern stack) rest)
        | Object_pattern (properties, rest) ->
          Long_lists.append (Long_lists.map (fun (property : Ast.property_pattern) -> defaulted stack property.value) properties) (optional_step (pattern stack) rest))
  and defaulted stack (d : Ast.defaulted_pattern) = Work (fun () -> pattern stack d.pattern :: optional_step (expression stack) d.default)
  and function_shape : 'name. opened_scope list -> 'name Ast.function_shape -> step =
   fun stack f ->
    Work
      (fun () ->
        let inner = open_scope stack f.locals f.base "a function" in
        let parameters =
          match f.parameters.binding with
          | Plain -> []
          | Patterned { items; rest } -> Long_lists.append (Long_lists.map (defaulted inner) items) (optional_step (pattern inner) rest)
        in
        Long_lists.append parameters (Long_lists.map (statement inner) f.statements))
  and statement stack (s : Ast.statement) =
    Work
      (fun () ->
        let each = expression stack in
        match s with
        | Expression e | Return e | Throw (e, _) -> [ each e ]
        | Declare (_, declarators) -> Long_lists.concat_map (fun (d : Ast.declarator) -> pattern stack d.pattern :: optional_step each d.init) declarators
        | Function_declaration { definition; slot = s } -> slot stack definition.name s; [ function_shape stack definition ]
        | If (test, yes, no) -> [ each test; statement stack yes; statement stack no ]
        | While loop -> [ each loop.test; statement stack loop.body ]
        | For loop ->
          let inner = open_scope stack loop.names loop.base "a for loop" in
          Long_lists.append (statement inner loop.init :: optional_step (expression inner) loop.test)
            (Long_lists.append (optional_step (expression inner) loop.update) [ statement inner loop.body ])
        | For_of loop ->
          let inner = open_scope stack loop.names loop.base "a for-of loop" in
          [ pattern inner loop.pattern; each loop.iterable; statement inner loop.body ]
        | Block_statement b -> [ block stack b ]
        | Try t ->
          let handler =
            optional_step
              (fun (handler : Ast.catch_clause) ->
                Work
                  (fun () ->
                    (match handler.bound with
                     | Some (bound, declared) when Ast.pattern_names bound <> declared.names ->
                       broken "F7: a catch clause at %d:%d has a scope that is not its binding's names" handler.position.line handler.position.column
                     | _ -> ());
                    let inner = open_if stack (Option.map snd handler.bound) "a catch clause" in
                    Long_lists.append (optional_step (fun (bound, _) -> pattern inner bound) handler.bound) [ block inner handler.body ]))
              t.handler
          in
          block stack t.block :: Long_lists.append handler (optional_step (block stack) t.finalizer)
        | Switch switched ->
          let discriminant = each switched.discriminant in
          let cases =
            Work
              (fun () ->
                let inner = open_if stack switched.scope "a switch" in
                Long_lists.concat_map (fun (c : Ast.case) -> Long_lists.append (optional_step (expression inner) c.test) (Long_lists.map (statement inner) c.statements)) switched.cases)
          in
          [ discriminant; cases ]
        | Labelled (_, inner) -> [ statement stack inner ]
        | Break _ | Continue _ | Empty -> [])
  and block stack (b : Ast.block) =
    Work
      (fun () ->
        let inner = open_if stack b.scope "a block" in
        Long_lists.map (statement inner) b.statements)
  in
  run [ block [] resolved.tree ];
  Hashtbl.length place_of_binding

(* F8: the class table beside the tree. A class in the tree is a
   declaration holding a maker (a Function of form Makes_instances); its
   key is the maker's position's offset, the class keyword's. Every class
   has exactly one entry there, and every entry belongs to a class. The
   entry's name is the maker's; its maker number is the maker's; its
   declarator positions are the declaration's, in order, each Desugared
   at the key (the desugaring gives every declarator the keyword's
   position, so this proves their count and origin, not which is which);
   its constructor number names a declarator's Ordinary function taking
   `this` first; its own methods and the class's own functions match one
   to one: each Method function taking `this` first under a key of a
   methods table the declaration holds is exactly one instance entry of
   that name and number, each declarator's Ordinary function not taking
   `this` (a static) is exactly one static entry whose desugared name is
   the declarator's and whose number is the function's, and no entry is
   left over; and its parent is the second class of the lineage the
   maker's instance is made with, an entry keyed before it. Gives the
   classes held. *)
let check_classes (tree : Ast.program) (classes : Class_desugaring.class_table) =
  let met = Hashtbl.create 16 in
  let key_of_class_name = Hashtbl.create 16 in
  Class_desugaring.Offset_map.iter (fun key (entry : Class_desugaring.class_entry) -> Hashtbl.replace key_of_class_name entry.class_name key) classes;
  let takes_this (f : Ast.function_definition) : bool = match f.parameters.names with first :: _ -> first.name = "this" | [] -> false in
  let class_met (maker : Ast.function_definition) (declarators : Ast.declarator list) =
    let key = maker.position.offset in
    let where = Printf.sprintf "the class at %d:%d (byte %d)" maker.position.line maker.position.column key in
    if Hashtbl.mem met key then broken "F8: two classes in the tree at byte %d" key;
    Hashtbl.replace met key ();
    let entry : Class_desugaring.class_entry =
      match Class_desugaring.Offset_map.find_opt key classes with Some entry -> entry | None -> broken "F8: %s has no class table entry" where
    in
    (match maker.name with
     | Some name when name = entry.class_name -> ()
     | _ -> broken "F8: %s's entry is named `%s`, not its maker's name" where entry.class_name);
    if maker.number <> entry.maker_number then broken "F8: %s's entry gives maker %d, but its maker is function %d" where entry.maker_number maker.number;
    let positions = Long_lists.map (fun (declarator : Ast.declarator) -> declarator.position) declarators in
    if positions <> entry.declarator_positions then broken "F8: %s's entry holds %d declarator positions, not its %d declarators'" where (List.length entry.declarator_positions) (List.length positions);
    List.iter
      (fun (position : Lexer.source_position) ->
        if position.origin <> Desugared || position.offset <> key then broken "F8: %s has a declarator position at %d:%d that is not Desugared at its keyword" where position.line position.column)
      entry.declarator_positions;
    (* The declarators' functions by number; and the class's own methods
       as the tree has them, each by (static, name, number), a static by
       its declarator's name: true once an entry has matched it. *)
    let declared_functions = Hashtbl.create 8 and own_in_tree = Hashtbl.create 8 in
    let own_met (static : bool) name (f : Ast.function_definition) = Hashtbl.replace own_in_tree (static, name, f.number) (ref false) in
    List.iter
      (fun (declarator : Ast.declarator) ->
        match (declarator.pattern, declarator.init) with
        | Leaf (To_name (name, _, _)), Some (Function f) ->
          Hashtbl.replace declared_functions f.number f;
          if f.form = Ordinary && not (takes_this f) then own_met true name f
        | _, Some (Function f) -> Hashtbl.replace declared_functions f.number f
        | _, Some (Object_lit (parts, _)) ->
          List.iter
            (fun (part : Ast.object_part) -> match part with Field { key; value = Function f } when f.form = Method && takes_this f -> own_met false key f | _ -> ())
            parts
        | _ -> ())
      declarators;
    (match Hashtbl.find_opt declared_functions entry.constructor_number with
     | Some f when f.form = Ordinary && takes_this f -> ()
     | _ -> broken "F8: %s's constructor number %d names no Ordinary function of its declarators taking `this`" where entry.constructor_number);
    List.iter
      (fun (own : Class_desugaring.class_method) ->
        let name_in_tree = if own.is_static then Class_desugaring.static_name entry.class_name own.method_name else own.method_name in
        let what = if own.is_static then "static" else "method" in
        match Hashtbl.find_opt own_in_tree (own.is_static, name_in_tree, own.method_number) with
        | Some matched when not !matched -> matched := true
        | Some _ -> broken "F8: %s's %s `%s` (function %d) has two entries" where what own.method_name own.method_number
        | None -> broken "F8: %s's %s `%s` (function %d) is none of the class's own %ss in the tree" where what own.method_name own.method_number what)
      entry.own_methods;
    (* The unmatched one of least number, so the report is the same on every run. *)
    let unmatched =
      Hashtbl.fold
        (fun ((_, _, number) as own) matched least ->
          match least with Some (_, _, least_number) when least_number < number -> least | _ -> if !matched then least else Some own)
        own_in_tree None
    in
    (match unmatched with
     | Some (static, name, number) -> broken "F8: %s's own %s `%s` (function %d) has no entry" where (if static then "static" else "method") name number
     | None -> ());
    let lineage =
      match maker.statements with
      | Declare (_, [ { init = Some (Instance (lineage, _)); _ } ]) :: _ -> lineage
      | _ -> broken "F8: %s's maker makes no instance first" where
    in
    let parent_in_lineage = match lineage with _ :: parent :: _ -> Some parent | _ -> None in
    if parent_in_lineage <> entry.parent_name then broken "F8: %s's entry names a parent its instances' lineage does not" where;
    match entry.parent_name with
    | None -> ()
    | Some parent ->
      let keyed_before = match Hashtbl.find_opt key_of_class_name parent with Some parent_key -> parent_key < key | None -> false in
      if not keyed_before then broken "F8: %s's parent `%s` has no entry before it" where parent
  in
  let on_statement (s : Ast.statement) =
    match s with
    | Declare (_, declarators) -> (
      let makers =
        List.filter_map (fun (declarator : Ast.declarator) -> match declarator.init with Some (Function f) when f.form = Makes_instances -> Some f | _ -> None) declarators
      in
      match makers with
      | [] -> ()
      | [ maker ] -> class_met maker declarators
      | _ -> broken "F8: one declaration holds %d makers" (List.length makers))
    | _ -> ()
  in
  block { on_expression = (fun _ -> ()); on_function_start = (fun () -> ()); on_function = (fun _ -> ()); on_position = (fun _ _ -> ()); on_parameter = ignore; on_pattern = ignore; on_statement } tree;
  Class_desugaring.Offset_map.iter (fun key (entry : Class_desugaring.class_entry) -> if not (Hashtbl.mem met key) then broken "F8: the entry for `%s` at byte %d is no class in the tree" entry.class_name key) classes;
  Hashtbl.length met
