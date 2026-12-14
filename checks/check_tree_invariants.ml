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
   - C1, operation keys: as check_operation_keys below says.
   - F6, node spans: as check_spans below says.
   - F7, binding ids: as check_bindings below says.

   It prints one line, `tree invariants: <inputs> inputs (<faults> parse
   faults), <functions> functions, <operators> operators, <positions>
   positions, <keys> operation keys, <spans> spans, <bindings> bindings hold`, or the first input that breaks a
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
      | Object_lit parts ->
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
      | To_index (receiver, key) -> [ expression v receiver; expression v key ])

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
              Work (fun () -> v.on_position None handler.position; Long_lists.append (optional_step (pattern v) handler.parameter) (Long_lists.map (statement v) handler.body.statements)))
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
  block { on_expression; on_function_start = (fun () -> ()); on_function = (fun _ -> ()); on_position = (fun _ _ -> ()); on_parameter = ignore; on_pattern = ignore } tree;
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
  block { on_expression; on_function_start = (fun () -> ()); on_function = (fun _ -> ()); on_position = (fun _ _ -> ()); on_parameter = ignore; on_pattern } tree;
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
  block { on_expression = (fun _ -> ()); on_function_start; on_function; on_position = (fun _ _ -> ()); on_parameter = ignore; on_pattern = ignore } tree;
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
  block { on_expression = (fun _ -> ()); on_function_start = (fun () -> ()); on_function = (fun _ -> ()); on_position; on_parameter; on_pattern = ignore } tree;
  !checked

(* F6: the spans of the ten nodes a trap may wrap. A Written node's span
   starts at a token's first byte and ends at a token's end, its own
   position inside it; the tokens between hold their brackets balanced
   (`(`, `[`, `{` and a template's head against `)`, `]`, `}` and its
   tail); a call's or an index's last token is its `)` or `]` (a named
   function expression's wrapper call, its function's `}`; `new C` of a
   class, any), a member's
   its key, a postfix update's its `++` or `--`; and no two spans of the
   tree cross (each pair is nested or apart), and each holds its direct
   operands (their spans, or a written name's spelling). A Desugared node's span is
   its position's token (the class keyword, or `super`) exactly. Gives how
   many spans were checked. *)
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
  (* A direct operand's bytes, where they are known: a spanned node's span,
     or a written name's spelling. *)
  let extent (e : Ast.expression) =
    match e with
    | Binary { span; _ } | Unary { span; _ } | Assign { span; _ } | Update { span; _ }
    | Call { span; _ } | Optional_call { span; _ } | Index { span; _ } | Optional_index { span; _ }
    | Member { span; _ } | Optional_member { span; _ } ->
      Some (span.start_offset, span.end_offset)
    | Name (name, _, position)
      when position.origin = Written
           && (match Hashtbl.find_opt index_starting position.offset with Some i -> tokens.(i).kind = Name name | None -> false) ->
      Some (position.offset, position.offset + String.length name)
    | _ -> None
  in
  let holds what (position : Lexer.source_position) (span : Ast.span) operands =
    if position.origin = Written then
      List.iter
        (fun operand ->
          match extent operand with
          | Some (start, stop) when start < span.start_offset || stop > span.end_offset ->
            broken "F6: %s at %d:%d spans bytes %d to %d, but an operand spans %d to %d" what position.line position.column span.start_offset span.end_offset start stop
          | _ -> ())
        operands
  in
  let arguments elements = Long_lists.map (fun (element : Ast.element) -> match element with Single e | Spread (e, _) -> e) elements in
  let on_operands (e : Ast.expression) =
    match e with
    | Binary { left; right; position; span; _ } -> holds "a Binary" position span [ left; right ]
    | Unary { operand; position; span; _ } -> holds "a Unary" position span [ operand ]
    | Assign { value; position; span; _ } -> holds "an Assign" position span [ value ]
    | Call { callee; arguments = given; position; span } | Optional_call { callee; arguments = given; position; span } -> holds "a Call" position span (callee :: arguments given)
    | Index { receiver; key; position; span } | Optional_index { receiver; key; position; span } -> holds "an Index" position span [ receiver; key ]
    | Member { receiver; position; span; _ } | Optional_member { receiver; position; span; _ } -> holds "a Member" position span [ receiver ]
    | _ -> ()
  in
  let any _ = true in
  let closes text (kind : Lexer.token_kind) = kind = Punct text in
  let named key (kind : Lexer.token_kind) = kind = Name key in
  let on_expression (e : Ast.expression) =
    on_operands e;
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
  block { on_expression; on_function_start = (fun () -> ()); on_function = (fun _ -> ()); on_position = (fun _ _ -> ()); on_parameter = ignore; on_pattern = ignore } tree;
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
  List.length sorted

(* F7: binding ids. A scope stack of this check's own, beside Resolve's
   and sharing nothing with it, walks the resolved tree: each scope it
   opens gets a serial, and a declaration or a Local slot names a place,
   (serial, index). The places and the binding ids must partition the
   declarations and slots alike: one binding per place and one place per
   binding. Besides, every id is below the program's binding_count; a
   scope opened has a minted base, and a node that opens none keeps the
   parser's unminted one; a slot's index names its own name in the scope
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
  let open_if stack names base what =
    match names with
    | Some names -> open_scope stack names base what
    | None -> if is_unminted base then stack else broken "F7: %s opens no scope, but its base is minted" what
  in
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
        | Object_lit parts -> Long_lists.map (fun (part : Ast.object_part) -> match part with Field { value; _ } -> each value | Object_spread (source, _) -> each source) parts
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
        | To_index (receiver, key) -> [ expression stack receiver; expression stack key ])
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
                    let inner = open_if stack (Option.map (fun _ -> handler.names) handler.parameter) handler.base "a catch clause" in
                    Long_lists.append (optional_step (pattern inner) handler.parameter) [ block inner handler.body ]))
              t.handler
          in
          block stack t.block :: Long_lists.append handler (optional_step (block stack) t.finalizer)
        | Switch switched ->
          let discriminant = each switched.discriminant in
          let cases =
            Work
              (fun () ->
                let inner = open_if stack switched.scope switched.base "a switch" in
                Long_lists.concat_map (fun (c : Ast.case) -> Long_lists.append (optional_step (expression inner) c.test) (Long_lists.map (statement inner) c.statements)) switched.cases)
          in
          [ discriminant; cases ]
        | Labelled (_, inner) -> [ statement stack inner ]
        | Break _ | Continue _ | Empty -> [])
  and block stack (b : Ast.block) =
    Work
      (fun () ->
        let inner = open_if stack b.scope b.base "a block" in
        Long_lists.map (statement inner) b.statements)
  in
  run [ block [] resolved.tree ];
  Hashtbl.length place_of_binding

let () =
  match Array.to_list Sys.argv with
  | _ :: (_ :: _ as folders) ->
    let all = List.concat_map Oracle_compare.inputs folders in
    let positions = ref 0 and keys = ref 0 and spans = ref 0 and bindings = ref 0 in
    let inputs, faults, functions, operators =
      List.fold_left
        (fun (inputs, faults, functions, operators) path ->
          let text = read path in
          match (Parser.unresolved_program text, Lexer.tokens text) with
          | Error _, _ -> (inputs + 1, faults + 1, functions, operators)
          | Ok _, Error _ -> (Printf.printf "tree invariants: %s parses, but its tokens fault\n" path; exit 1)
          | Ok tree, Ok tokens -> (
            match (check_function_numbers tree, check_operator_positions tokens tree, check_origins tokens tree, check_operation_keys tree, check_spans tokens tree, check_bindings (Resolve.program tree Ast.Core)) with
            | held, operators_held, positions_held, keys_held, spans_held, bindings_held ->
              positions := !positions + positions_held;
              keys := !keys + keys_held;
              spans := !spans + spans_held;
              bindings := !bindings + bindings_held;
              (inputs + 1, faults, functions + held, operators + operators_held)
            | exception Broken why ->
              Printf.printf "tree invariants: %d inputs held; %s breaks one: %s\n" inputs path why;
              exit 1))
        (0, 0, 0, 0) all
    in
    if inputs = 0 then (print_endline "tree invariants: no inputs"; exit 1);
    if functions = 0 || operators = 0 || !positions = 0 || !keys = 0 || !spans = 0 || !bindings = 0 then
      (Printf.printf "tree invariants: %d inputs, %d functions, %d operators, %d positions, %d operation keys, %d spans, %d bindings: a rule checked nothing\n" inputs functions operators !positions !keys !spans !bindings; exit 1);
    Printf.printf "tree invariants: %d inputs (%d parse faults), %d functions, %d operators, %d positions, %d operation keys, %d spans, %d bindings hold\n" inputs faults functions operators !positions !keys !spans !bindings
  | _ ->
    prerr_endline "usage: check_tree_invariants.exe <folder>...";
    exit 2
