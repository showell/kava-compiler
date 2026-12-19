open Ast

type local = Binding.t

type temporary = Temporary of int [@@unboxed]

type hold = Hold of int [@@unboxed]

type kept = Given_to_its_place | Until_statement_end of temporary | Until_scope_end of hold

type counted = { shares : bool; kept : kept }

type builtin =
  | Div_trunc
  | Div_floor
  | Wrap_i32
  | To_i32
  | To_i64
  | To_number
  | Number_of_text
  | Math of string

type old_text = Old_kept | Old_dropped

type append = In_place | Joined of { old_held : bool; old : old_text }

type exit = Break_to of int | Continue_to of int

type key = Ast.expression

type statement_key = Ast.statement

type expression = { form : form; key : key; position : Lexer.source_position option }

and form =
  | Constant_text of string
  | Integer_constant of int64
  | Number_constant of float
  | Boolean_constant of bool
  | Read of local
  | Counted of counted * expression
  | Unary of unary_operator * expression
  | Binary of binary_operator * expression * expression
  | Joined_text of piece * piece
  | Template of string * (piece * string) list
  | Text_of of made
  | Text_length of expression
  | Text_slice of { text : expression; from : expression; upto : expression; at : Lexer.source_position }
  | Array_literal of expression list
  | Array_length of expression
  | Item of { array : expression; index : expression }
  | Store_item of { array : expression; index : expression; value : expression; old : old_text }
  | Push of { array : expression; value : expression }
  | Joined_items of { array : expression; separator : expression; at : Lexer.source_position }
  | Program_arguments
  | Call of { callee : Binding.t; arguments : expression list }
  | Builtin of { builtin : builtin; arguments : expression list; at : Lexer.source_position }
  | Logical of { operator : logical_operator; left : expression; right : part }
  | Conditional of { test : expression; arms : arms }
  | Write of { place : place; value : expression }
  | Compound of { place : place; operator : binary_operator; value : expression }
  | Step of { place : place; step : step; fixity : fixity }

and piece = Text_piece of expression | Made of made

and made = Of_integer of expression | Of_boolean of expression | Of_number of expression | Of_value of expression

and arms = Selectable of expression * expression | Branched of part * part

and place = local

and part = { run : expression; then_dropped : temporary list }

type statement =
  | Run of part
  | Print of part
  | Declare of { local : local; value : part; held : hold option; position : Lexer.source_position }
  | Text_write of { place : place; value : part; old : old_text; position : Lexer.source_position }
  | Text_append of { place : place; right : piece; then_dropped : temporary list; append : append; position : Lexer.source_position }
  | If of { test : part; yes : block; no : block; key : statement_key }
  | Loop of { test_first : part option; body : block; update : statement list; test_after : part option; labels : int list; key : statement_key }
  | Items of { array : part; item : local; item_held : hold option; body : block; labels : int list }
  | Switch of { discriminant : part; discriminant_held : hold option; cases : case list }
  | Scope of block
  | Leave of { exit : exit; releases : hold list }
  | Return of { value : part option; releases : hold list }

and block = { statements : statement list; holds : hold list }

and case = { test : part option; body : block }

type function_body = { binding : Binding.t; parameters : local list; held_parameters : (local * hold) list; body : block }

type program = { functions : function_body list; entry : block }

type refusal = { what : string; position : Lexer.source_position option }

exception Refused of refusal

let refuse what position = raise (Refused { what; position })

let rec number_shaped facts (e : Ast.expression) : bool =
  match Node_kinds.natural facts e with
  | Some Value_kind.Number -> true
  | Some _ -> false
  | None -> (
      match e with
      | Number _ -> true
      | Unary { operator = Negate | Plus; operand; _ } -> numeric_shaped facts operand
      | Binary { operator = Add | Subtract | Multiply | Divide; left; right; _ } -> numeric_shaped facts left && numeric_shaped facts right
      | _ -> false)

and numeric_shaped facts (e : Ast.expression) : bool = Node_kinds.natural facts e = Some Value_kind.Integer || number_shaped facts e

type breakable = { labels : int list; is_loop : bool; depth : int }

type builder = {
  facts : Program_facts.t;
  counts : String_counts.t;
  mutable next : int;
  mutable temporaries : temporary list;
  mutable blocks : hold list ref list;
  mutable breakables : breakable list;
  mutable root : Ast.expression option;
}

let fresh b =
  b.next <- b.next + 1;
  b.next

let held_in_block b h =
  match b.blocks with
  | holds :: _ -> holds := h :: !holds
  | [] -> refuse "a value held outside every block" None

let is_text_binding b binding : bool = Program_facts.binding_kind b.facts binding = Some Value_kind.Text

let is_text_array b (receiver : Ast.expression) : bool = Node_kinds.natural b.facts receiver = Some (Value_kind.Array Kava_types.Text)

let counting b (action : String_counts.action) : counted option =
  let temporary () =
    let t = Temporary (fresh b) in
    b.temporaries <- t :: b.temporaries;
    Until_statement_end t
  in
  let scope_hold () =
    let h = Hold (fresh b) in
    held_in_block b h;
    Until_scope_end h
  in
  match action with
  | Nothing -> None
  | Share -> Some { shares = true; kept = Given_to_its_place }
  | Drop_after -> Some { shares = false; kept = temporary () }
  | Share_drop_after -> Some { shares = true; kept = temporary () }
  | Held -> Some { shares = false; kept = scope_hold () }
  | Share_held -> Some { shares = true; kept = scope_hold () }

let builtin_names = [ ("divTrunc", Div_trunc); ("divFloor", Div_floor); ("wrapI32", Wrap_i32); ("toI32", To_i32); ("toI64", To_i64); ("toNumber", To_number); ("Number", Number_of_text) ]

let builtin_text (f : builtin) : string =
  match f with Math key -> "a call of Math." ^ key | _ -> "a call of " ^ fst (List.find (fun (_, g) -> g = f) builtin_names)

let callee_text (callee : Ast.expression) : string =
  match callee with
  | Name (name, _, _) -> "a call of " ^ name
  | Member { receiver = Name (owner, _, _); key; _ } -> "a call of " ^ owner ^ "." ^ key
  | Member { key; _ } -> "a call of a value's method " ^ key
  | _ -> "a call of a function value"

let other_expression = "an expression other than an integer's or a boolean's"

let rec expression b (e : Ast.expression) : expression =
  let position = Ast_places.expression_place e in
  let made = { form = form b e; key = e; position } in
  match counting b (String_counts.action b.counts e) with
  | Some c -> { form = Counted (c, made); key = e; position }
  | None -> made

and part b (e : Ast.expression) : part =
  let outer = b.temporaries in
  b.temporaries <- [];
  let run = expression b e in
  let then_dropped = List.rev b.temporaries in
  b.temporaries <- outer;
  { run; then_dropped }

and piece b (e : Ast.expression) : piece =
  match Node_kinds.natural b.facts e with
  | Some Value_kind.Text -> Text_piece (expression b e)
  | Some Value_kind.Integer -> Made (Of_integer (expression b e))
  | Some Value_kind.Boolean -> Made (Of_boolean (expression b e))
  | Some Value_kind.Number -> Made (Of_number (expression b e))
  | None when number_shaped b.facts e -> Made (Of_number (expression b e))
  | None -> Made (Of_value (expression b e))
  | _ -> refuse "a piece of a string other than a string, an integer, a boolean or a number" (Ast_places.expression_place e)

and singles what (items : Ast.element list) =
  Long_lists.map (function Ast.Single x -> x | Spread (_, p) -> refuse what (Some p)) items

and form b (e : Ast.expression) : form =
  let facts = b.facts in
  let place = Ast_places.expression_place e in
  match e with
  | Number _ -> (
      match Node_kinds.literal facts e with
      | { kind = Value_kind.Integer; value } -> Integer_constant (Int64.of_float value)
      | { kind = Value_kind.Number; value } -> Number_constant value
      | _ -> refuse "a number (f64)" place)
  | Text s -> Constant_text s
  | Template (first :: _, [], _) -> Constant_text first
  | Template (first :: rest, expressions, _) -> Template (first, Long_lists.map (fun (e, after) -> (piece b e, after)) (Long_lists.combine expressions rest))
  | Template ([], _, _) -> refuse "a template with no text" place
  | Boolean v -> Boolean_constant v
  | Name ("Infinity", (Global _ | Undeclared), _) -> Number_constant Float.infinity
  | Name ("NaN", (Global _ | Undeclared), _) -> Number_constant Float.nan
  | Name (_, Local { binding; _ }, _) -> Read binding
  | Name _ -> refuse other_expression place
  | Unary { operator; operand; _ } -> Unary (operator, expression b operand)
  | Binary { operator = Add; left; right; _ } when Node_kinds.natural facts e = Some Value_kind.Text -> Joined_text (piece b left, piece b right)
  | Binary { operator; left; right; _ } ->
      let l = expression b left in
      Binary (operator, l, expression b right)
  | Member { receiver = Name ("process", (Global _ | Undeclared), _); key = "argv"; _ } -> Program_arguments
  | Member { receiver; key = "length"; _ } when Node_kinds.natural facts receiver = Some Value_kind.Text -> Text_length (expression b receiver)
  | Member { receiver; key = "length"; _ } when (match Node_kinds.natural facts receiver with Some (Value_kind.Array _) -> true | _ -> false) ->
      Array_length (expression b receiver)
  | Member _ -> refuse other_expression place
  | Array_lit (items, _) -> Array_literal (Long_lists.map (expression b) (singles "an array literal with a spread (X3)" items))
  | Index { receiver; key; _ } ->
      let array = expression b receiver in
      Item { array; index = expression b key }
  | Logical (operator, left, right) ->
      let left = expression b left in
      Logical { operator; left; right = part b right }
  | Conditional (test, yes, no) ->
      let test = expression b test in
      let yes = part b yes and no = part b no in
      let arms =
        if yes.then_dropped = [] && no.then_dropped = [] && not (String_counts.is_owned_conditional b.counts e) then Selectable (yes.run, no.run)
        else Branched (yes, no)
      in
      Conditional { test; arms }
  | Assign { target = To_name (_, Local { binding; _ }, _); position; _ } when is_text_binding b binding ->
      refuse "a string assignment used as a value" (Some position)
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value; _ } -> Write { place = binding; value = expression b value }
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Combine operator; value; _ } ->
      Compound { place = binding; operator; value = expression b value }
  | Assign { target = To_index { receiver; _ }; position; _ } when is_text_array b receiver && not (match b.root with Some root -> root == e | None -> false) ->
      refuse "a string assignment used as a value" (Some position)
  | Assign { target = To_index { receiver; key; _ }; operator = Set; value; _ } ->
      let array = expression b receiver in
      let index = expression b key in
      Store_item { array; index; value = expression b value; old = (if is_text_array b receiver then Old_dropped else Old_kept) }
  | Assign { position; _ } -> refuse "an assignment other than to a local binding (=, +=, -=, *=, %= and the bitwise ones)" (Some position)
  | Update { target = To_name (_, Local { binding; _ }, _); step; fixity; _ } -> Step { place = binding; step; fixity }
  | Update { position; _ } -> refuse "a step of anything but a local binding" (Some position)
  | Call { callee = Name (_, Local { binding; _ }, _); arguments; _ } when Program_facts.Binding_table.mem facts.functions binding ->
      Call { callee = binding; arguments = Long_lists.map (expression b) (singles "a call with a spread argument" arguments) }
  | Call { callee = Name ("String", (Global _ | Undeclared), _); arguments = [ Single a ]; position; _ } -> (
      match piece b a with
      | Made m -> Text_of m
      | Text_piece _ -> refuse "`String` of a string (its text is itself)" (Some position))
  | Call { callee = Name (name, (Global _ | Undeclared), at) as callee; arguments; position; _ } -> (
      match List.assoc_opt name builtin_names with
      | Some builtin -> Builtin { builtin; arguments = Long_lists.map (expression b) (singles (callee_text callee) arguments); at }
      | None -> refuse (callee_text callee) (Some position))
  | Call { callee = Member { receiver = Name ("Math", (Global _ | Undeclared), _); key; position = at; _ }; arguments; _ } ->
      Builtin { builtin = Math key; arguments = Long_lists.map (expression b) (singles "a spread argument of Math's" arguments); at }
  | Call { callee = Member { receiver; key = "push"; _ }; arguments = [ Single x ]; _ }
    when (match Node_kinds.natural facts receiver with Some (Value_kind.Array _) -> true | _ -> false) ->
      let array = expression b receiver in
      Push { array; value = expression b x }
  | Call { callee = Member { receiver; key = "slice"; position = at; _ }; arguments = [ Single a; Single z ]; _ } when Node_kinds.natural facts receiver = Some Value_kind.Text ->
      let text = expression b receiver in
      let from = expression b a in
      Text_slice { text; from; upto = expression b z; at }
  | Call { callee = Member { receiver; key = "join"; position = at; _ }; arguments = [ Single separator ]; _ }
    when Node_kinds.natural facts receiver = Some (Value_kind.Array Kava_types.Text) ->
      let array = expression b receiver in
      Joined_items { array; separator = expression b separator; at }
  | Call { callee; position; _ } -> refuse (callee_text callee) (Some position)
  | Null | Undefined | Object_lit _ | Optional_member _ | Optional_index _ | Optional_call _ | Chain _ | Function _ | Destructure _ | New _ | Instance _
  | Instance_of _ ->
      refuse other_expression place

let opened b = b.blocks <- ref [] :: b.blocks

let closed b statements : block =
  match b.blocks with
  | holds :: outer ->
      b.blocks <- outer;
      { statements; holds = !holds }
  | [] -> refuse "a block closed that was never opened" None

let releases b ~depth =
  let open_blocks = List.length b.blocks in
  Long_lists.concat_map (fun holds -> !holds) (List.filteri (fun i _ -> open_blocks - i > depth) b.blocks)

let exit_index b ~is_target =
  let rec find i = function
    | [] -> None
    | br :: rest -> if is_target br then Some (i, br) else find (i + 1) rest
  in
  find 0 b.breakables

let loop_body b ~labels ~is_loop make =
  b.breakables <- { labels; is_loop; depth = List.length b.blocks } :: b.breakables;
  let result = make () in
  b.breakables <- List.tl b.breakables;
  result

let refused_form (s : Ast.statement) =
  let what, place = Ast_places.statement_form s in
  refuse what place

let rec statements b (ss : Ast.statement list) : statement list = List.concat_map (statement b) ss

and nested_block b (s : Ast.statement) : block =
  opened b;
  let inner = match s with Block_statement { statements = ss; _ } -> statements b ss | s -> statement b s in
  closed b inner

and text_write b (e : Ast.expression) binding : statement =
  let counted : bool = String_counts.is_counted_name b.counts binding in
  let position = match e with Assign { position; _ } -> position | _ -> refuse "a string write that is no assignment" (Ast_places.expression_place e) in
  match e, String_counts.append_plan b.counts e with
  | Assign { operator = Combine Add; value; _ }, Some { in_place = true; _ }
  | Assign { operator = Set; value = Binary { operator = Add; right = value; _ }; _ }, Some { in_place = true; _ } ->
      let r = text_piece_part b value in
      Text_append { place = binding; right = fst r; then_dropped = snd r; append = In_place; position }
  | Assign { operator = Combine Add; value; _ }, plan ->
      let old_held : bool = String_counts.is_target_read_held b.counts e || (match plan with Some p -> p.old_held | None -> false) in
      let r = text_piece_part b value in
      Text_append { place = binding; right = fst r; then_dropped = snd r; append = Joined { old_held; old = (if counted then Old_dropped else Old_kept) }; position }
  | Assign { operator = Set; value; _ }, _ -> Text_write { place = binding; value = part b value; old = (if counted then Old_dropped else Old_kept); position }
  | _ -> refuse "a compound assignment to something other than an integer or a string's `+=`" (Ast_places.expression_place e)

and text_piece_part b (e : Ast.expression) =
  let outer = b.temporaries in
  b.temporaries <- [];
  let p = piece b e in
  let then_dropped = List.rev b.temporaries in
  b.temporaries <- outer;
  (p, then_dropped)

and statement b (s : Ast.statement) : statement list =
  match s with
  | Expression (Call { callee; arguments = [ Single text ]; _ }) when is_print_line callee -> [ Print (part b text) ]
  | Expression (Call { callee; position; _ }) when is_print_line callee -> refuse "print_line of other than one string" (Some position)
  | Expression (Assign { target = To_name (_, Local { binding; _ }, _); _ } as e) when is_text_binding b binding -> [ text_write b e binding ]
  | Expression e ->
      b.root <- Some e;
      [ Run (part b e) ]
  | Declare ((Let | Const), declarators) ->
      Long_lists.map
        (fun (d : Ast.declarator) ->
          match d.pattern, d.init with
          | Leaf (To_name (_, Local { binding; _ }, _)), Some init ->
              let value = part b init in
              let held =
                if is_text_binding b binding && String_counts.is_holding b.counts binding then begin
                  let h = Hold (fresh b) in
                  held_in_block b h;
                  Some h
                end
                else None
              in
              Declare { local = binding; value; held; position = d.position }
          | _ -> refuse "a declaration other than one name with its value" (Some d.position))
        declarators
  | Declare (Self_name, _) | Throw _ | Try _ -> refused_form s
  | If (test, yes, no) ->
      let test = part b test in
      let yes = nested_block b yes in
      [ If { test; yes; no = nested_block b no; key = s } ]
  | While { test; body; order = Test_first; labels } ->
      let test_first = part b test in
      let body = loop_body b ~labels ~is_loop:true (fun () -> nested_block b body) in
      [ Loop { test_first = Some test_first; body; update = []; test_after = None; labels; key = s } ]
  | While { test; body; order = Test_after; labels } ->
      let body = loop_body b ~labels ~is_loop:true (fun () -> nested_block b body) in
      [ Loop { test_first = None; body; update = []; test_after = Some (part b test); labels; key = s } ]
  | For { init; test; update; body; labels; _ } ->
      opened b;
      let init = statement b init in
      let test_first = Option.map (part b) test in
      let body = loop_body b ~labels ~is_loop:true (fun () -> nested_block b body) in
      let update = match update with Some u -> statement b (Expression u) | None -> [] in
      [ Scope (closed b (Long_lists.append init [ Loop { test_first; body; update; test_after = None; labels; key = s } ])) ]
  | For_of { labels; pattern = Leaf (To_name (_, Local { binding; _ }, _)); iterable; body; _ }
    when (match Node_kinds.natural b.facts iterable with Some (Value_kind.Array _) -> true | _ -> false) ->
      let array = part b iterable in
      let item_held = ref None in
      let body =
        loop_body b ~labels ~is_loop:true (fun () ->
            opened b;
            if is_text_binding b binding && String_counts.is_holding b.counts binding then begin
              let h = Hold (fresh b) in
              held_in_block b h;
              item_held := Some h
            end;
            let inner = match body with Block_statement { statements = ss; _ } -> statements b ss | s -> statement b s in
            closed b inner)
      in
      [ Items { array; item = binding; item_held = !item_held; body; labels } ]
  | For_of { pattern = Leaf _; iterable; _ } -> refuse "an item of something other than an array" (Ast_places.expression_place iterable)
  | For_of _ -> refused_form s
  | Block_statement { statements = ss; _ } ->
      opened b;
      let inner = statements b ss in
      [ Scope (closed b inner) ]
  | Break label -> (
      let is_target br : bool = match label with None -> true | Some l -> br.is_loop && List.mem l br.labels in
      match exit_index b ~is_target with
      | Some (i, br) -> [ Leave { exit = Break_to i; releases = releases b ~depth:br.depth } ]
      | None -> refuse "a labelled `break` out of a statement other than a loop" None)
  | Continue None -> (
      match exit_index b ~is_target:(fun br -> br.is_loop) with
      | Some (i, br) -> [ Leave { exit = Continue_to i; releases = releases b ~depth:br.depth } ]
      | None -> refuse "a continue outside a loop" None)
  | Continue (Some _) -> refuse "a labelled `continue` (no program needs one)" None
  | Labelled (_, inner) -> statement b inner
  | Switch { discriminant; cases; _ } ->
      opened b;
      let d = part b discriminant in
      let discriminant_held = match d.run.form with Counted ({ kept = Until_scope_end h; _ }, _) -> Some h | _ -> None in
      let cases =
        loop_body b ~labels:[] ~is_loop:false (fun () ->
            Long_lists.map
              (fun (c : Ast.case) ->
                let test = Option.map (part b) c.test in
                opened b;
                let inner = statements b c.statements in
                { test; body = closed b inner })
              cases)
      in
      [ Scope (closed b [ Switch { discriminant = d; discriminant_held; cases } ]) ]
  | Return Undefined -> [ Return { value = None; releases = releases b ~depth:0 } ]
  | Return e ->
      let value = part b e in
      [ Return { value = Some value; releases = releases b ~depth:0 } ]
  | Empty -> []
  | Function_declaration { slot = Local { binding; _ }; _ } when Program_facts.Binding_table.mem b.facts.functions binding -> []
  | Function_declaration _ -> refused_form s

let function_body b (binding, (f : Program_facts.top_function)) : function_body =
  let definition = f.definition in
  let parameters = Long_lists.mapi (fun i _ -> Binding.nth definition.base i) definition.parameters.names in
  opened b;
  let held_parameters =
    List.filter_map
      (fun p ->
        if is_text_binding b p && String_counts.is_holding b.counts p then begin
          let h = Hold (fresh b) in
          held_in_block b h;
          Some (p, h)
        end
        else None)
      parameters
  in
  let inner = statements b definition.statements in
  { binding; parameters; held_parameters; body = closed b inner }

let expressions (p : program) : expression list =
  let found = ref [] in
  let rec expression (e : expression) =
    found := e :: !found;
    form e.form
  and form (f : form) =
    match f with
    | Constant_text _ | Integer_constant _ | Number_constant _ | Boolean_constant _ | Read _ | Program_arguments | Step _ -> ()
    | Counted (_, e) | Unary (_, e) | Text_length e | Array_length e | Write { value = e; _ } | Compound { value = e; _ } -> expression e
    | Binary (_, a, c) | Item { array = a; index = c } | Push { array = a; value = c } | Joined_items { array = a; separator = c; _ } ->
        expression a;
        expression c
    | Joined_text (a, c) ->
        piece a;
        piece c
    | Template (_, pieces) -> List.iter (fun (p, _) -> piece p) pieces
    | Text_of m -> made m
    | Text_slice { text; from; upto; _ } -> List.iter expression [ text; from; upto ]
    | Store_item { array; index; value; _ } -> List.iter expression [ array; index; value ]
    | Array_literal es | Call { arguments = es; _ } | Builtin { arguments = es; _ } -> List.iter expression es
    | Logical { left; right; _ } ->
        expression left;
        part right
    | Conditional { test; arms } -> (
        expression test;
        match arms with
        | Selectable (y, n) ->
            expression y;
            expression n
        | Branched (y, n) ->
            part y;
            part n)
  and piece (p : piece) = match p with Text_piece e -> expression e | Made m -> made m
  and made (m : made) = match m with Of_integer e | Of_boolean e | Of_number e | Of_value e -> expression e
  and part (p : part) = expression p.run
  and statement (s : statement) =
    match s with
    | Run p | Print p | Declare { value = p; _ } | Text_write { value = p; _ } -> part p
    | Text_append { right; _ } -> piece right
    | If { test; yes; no; _ } ->
        part test;
        block yes;
        block no
    | Loop { test_first; body; update; test_after; _ } ->
        Option.iter part test_first;
        block body;
        List.iter statement update;
        Option.iter part test_after
    | Items { array; body; _ } ->
        part array;
        block body
    | Switch { discriminant; cases; _ } ->
        part discriminant;
        List.iter
          (fun (c : case) ->
            Option.iter part c.test;
            block c.body)
          cases
    | Scope b -> block b
    | Leave _ -> ()
    | Return { value; _ } -> Option.iter part value
  and block (b : block) = List.iter statement b.statements in
  List.iter (fun (f : function_body) -> block f.body) p.functions;
  block p.entry;
  List.rev !found

let top_functions (facts : Program_facts.t) : (Binding.t * Program_facts.top_function) list =
  Long_lists.map (fun (binding, (_, f)) -> (binding, f))
    (List.sort (fun (_, (a, _)) (_, (c, _)) -> compare a c) (Program_facts.Binding_table.fold (fun binding entry acc -> (binding, entry) :: acc) facts.functions []))

let node_key (e : Ast.expression) : key = e

module Key_table = Program_facts.Node_table

let natural facts (e : expression) : Value_kind.t option = Node_kinds.natural facts e.key

let arm_kind facts (e : expression) : Value_kind.t option = Node_kinds.arm_kind facts e.key

let compared facts ~operator (left : expression) (right : expression) = Node_kinds.compared facts ~operator left.key right.key

let is_number facts (e : expression) : bool = number_shaped facts e.key

let planned facts census ~budget ~constant_kind ~kind (e : expression) : If_conversion.plan =
  If_conversion.planned facts census ~budget ~constant_kind ~is_proved_read:(fun _ -> false) ~kind e.key

let planned_step facts ~constant_kind ~is_target_local (s : statement_key) = If_conversion.planned_step facts ~constant_kind ~is_target_local s

let inlining_plan inlining ~context ~in_start ~read_literal (e : expression) binding : Inlining.plan option =
  let given = match e.key with Call { arguments; _ } -> arguments | _ -> [] in
  Inlining.plan inlining ~context ~in_start ~read_literal ~call:e.key binding given

type limit = Constant_limit of int64 | Local_limit of local | Length_limit of local

type span = { index : local; limit : limit; arrays : local list; accesses : (key * local) list; span_at : Lexer.source_position option }

let loop_span ~lays_out facts (s : statement_key) : span option =
  Option.map
    (fun (plan : Loop_spans.t) ->
      let limit =
        match plan.limit with
        | Number (f, _, _) -> Constant_limit (Int64.of_float f)
        | Name (_, Local { binding; _ }, _) -> Local_limit binding
        | Member { receiver = Name (_, Local { binding; _ }, _); key = "length"; _ } -> Length_limit binding
        | _ -> failwith "kava bug: a proved loop's limit of another form"
      in
      { index = plan.index; limit; arrays = plan.arrays; accesses = plan.accesses; span_at = snd (Ast_places.statement_form s) })
    (Loop_spans.of_loop ~lays_out facts s)

let rec writes (e : expression) : bool =
  match e.form with
  | Write _ | Compound _ | Step _ | Store_item _ | Call _ | Builtin _ | Push _ | Text_slice _ | Joined_items _ | Text_of _ -> true
  | Counted (_, inner) | Unary (_, inner) -> writes inner
  | Binary (_, left, right) -> writes left || writes right
  | Joined_text (left, right) -> piece_writes left || piece_writes right
  | Logical { left; right; _ } -> writes left || writes right.run
  | Conditional { test; arms = Selectable (yes, no) } -> writes test || writes yes || writes no
  | Conditional { test; arms = Branched (yes, no) } -> writes test || writes yes.run || writes no.run
  | Constant_text _ | Integer_constant _ | Number_constant _ | Boolean_constant _ | Read _ | Template _ | Array_literal _ | Text_length _ | Array_length _ | Item _
  | Program_arguments ->
      false

and piece_writes (p : piece) : bool = match p with Text_piece e | Made (Of_integer e | Of_boolean e | Of_number e | Of_value e) -> writes e

let of_program (read : Kava_program.read) (facts : Program_facts.t) (counts : String_counts.t) : (program, refusal) result =
  let b = { facts; counts; next = 0; temporaries = []; blocks = []; breakables = []; root = None } in
  match
    let functions = Long_lists.map (function_body b) (top_functions facts) in
    opened b;
    let entry = closed b (statements b read.compilers_tree.statements) in
    { functions; entry }
  with
  | program -> Ok program
  | exception Refused r -> Error r
