(* The typing walk: expressions, declarations, statements and function
   bodies, one recursive knot. Roc oracles: KavaTypingExpressions,
   KavaTypingDeclarations, KavaTypingStatements and KavaTypingFunctions.

   One walk (C7): a want known before an expression is walked is passed
   down; an integer literal whose type its sibling decides is typed by
   [settle], which visits only its literal part, once. [here] is the place
   a literal's refusal names, set where the Roc sets it and never restored
   but at a function's end. *)

open Known
module State = Typing_state

let spelling = Expression_text.spelling

(* The nodes [first_place] has stepped down, for the growth tests: a walk
   that finds a place at every level of a spine is quadratic in time and
   allocates nothing, so only a count shows it. *)
let place_steps = ref 0

let place_steps_taken () = !place_steps

(* Where an expression starts, if the tree places it: down its left spine
   by a loop, each node's own place the fallback for what is under it. *)
let first_place (code : Ast.expression) : Lexer.source_position option =
  let rec down (code : Ast.expression) fallback =
    incr place_steps;
    match code with
    | Name (_, _, at) | New (_, _, at) -> Some at
    | Unary { position; _ } | Assign { position; _ } | Update { position; _ } -> Some position
    | Binary { left; position; _ } -> down left (Some position)
    | Member { receiver; position; _ } | Index { receiver; position; _ } -> down receiver (Some position)
    | Call { callee; position; _ } -> down callee (Some position)
    | Logical (_, left, _) -> down left fallback
    | Conditional (test, _, _) -> down test fallback
    | _ -> fallback
  in
  down code None

let start_place code fallback = match first_place code with Some place -> place | None -> fallback

(* A void call's value where a value is used: refused by name, since a
   void gives none (the x22 review's M1, the x23 review's F4). The one
   check, run by [expression] at every call it walks, but the call whose
   value is discarded ([State.discarded_call]: a statement of its own, a
   loop's update, a result a function with no result type passes on). *)
let void_value_refused (state : State.t) (code : Ast.expression) (known : known) =
  match known with
  | Unknown { why = Call_void { callee; is_said }; _ } -> State.refused state (start_place code state.here) (Typing_texts.void_value_refusal ~callee ~is_said)
  | _ -> ()

let is_quotient (code : Ast.expression) : bool = match code with Binary { operator = Divide; _ } -> true | _ -> false

let is_comparison (operator : Ast.binary_operator) : bool =
  match operator with Strict_equal | Strict_not_equal | Less | Less_or_equal | Greater | Greater_or_equal -> true | _ -> false

let is_bitwise (operator : Ast.binary_operator) : bool =
  match operator with Bit_and | Bit_or | Bit_exclusive_or | Shift_left | Shift_right | Shift_right_unsigned -> true | _ -> false

(* An optional chain's plain form, at the same places. *)
let rec plain_chain (code : Ast.expression) : Ast.expression =
  match code with
  | Optional_member { receiver; key; position; span } | Member { receiver; key; position; span } -> Member { receiver = plain_chain receiver; key; position; span }
  | Optional_index { receiver; key; position; span } | Index { receiver; key; position; span } -> Index { receiver = plain_chain receiver; key; position; span }
  | Optional_call { callee; arguments; position; span } | Call { callee; arguments; position; span } -> Call { callee = plain_chain callee; arguments; position; span }
  | _ -> code

let method_receiver (code : Ast.expression) =
  match code with Call { callee = Member { receiver = Name (name, _, _); _ }; _ } -> Some name | _ -> None

(* The type of a value that is text by construction (a string or template
   literal, `String(n)`'s answer, `typeof`'s answer): in typed code it is a
   `string`, as a typed string is, so a local it starts infers `string`, a
   comparison with a number is refused, and its methods' answers are typed;
   in untyped code it stays JavaScript's own. *)
let made_text (state : State.t) : known = if State.is_typed_code state then Declared Text else Plain Text

(* The answer of a method of an array written with no typed place whose
   items agree on one scalar type kava proves (Typing_reads.agreed_item):
   the type it answers for an array of that item, as a typed array's
   (array_method). Narrow on purpose: the literal itself stays untyped in
   comparisons and local inference. *)
let literal_array_answer method_name : Kava_types.shape option =
  match method_name with
  | "join" -> Some Text
  | "includes" -> Some Boolean
  | "indexOf" | "lastIndexOf" -> Some (Whole I64)
  | _ -> None

(* Whether [code] is such a method's answer: classified in typed code as a
   typed array's answer is. *)
let is_literal_array_answer (code : Ast.expression) : bool =
  match code with Call { callee = Member { receiver = Array_lit _; key; _ }; _ } -> literal_array_answer key <> None | _ -> false

let pattern_leaves (pattern : Ast.pattern) =
  let rec add leaves (pattern : Ast.pattern) =
    match pattern with
    | Leaf target -> target :: leaves
    | Array_pattern (items, rest) ->
      add_rest (List.fold_left (fun leaves (item : Ast.array_item) -> match item with Item { pattern; _ } -> add leaves pattern | Hole -> leaves) leaves items) rest
    | Object_pattern (properties, rest) -> add_rest (List.fold_left (fun leaves (property : Ast.property_pattern) -> add leaves property.value.pattern) leaves properties) rest
  and add_rest leaves rest = match rest with Some inner -> add leaves inner | None -> leaves in
  List.rev (add [] pattern)

(* Whether no way reaches the end of the statements. *)
let rec ends (codes : Ast.statement list) =
  match List.rev (List.filter (fun (code : Ast.statement) -> match code with Function_declaration _ -> false | _ -> true) codes) with
  | last :: _ -> statement_ends last
  | [] -> false

and statement_ends (code : Ast.statement) =
  match code with
  | Return _ | Throw _ -> true
  | If (_, yes, no) -> statement_ends yes && statement_ends no
  | Block_statement inner -> ends inner.statements
  | Try { block; handler = Some clause; _ } -> ends block.statements && ends clause.body.statements
  | Switch switch ->
    let has_default : bool = List.exists (fun (each : Ast.case) -> each.test = None) switch.cases in
    let last_ends = match List.rev switch.cases with last :: _ -> ends last.statements | [] -> false in
    let broken = List.exists (fun (each : Ast.case) -> List.exists breaks_out each.statements) switch.cases in
    has_default && last_ends && not broken
  | Labelled (label, body) -> statement_ends body && not (breaks_label body label)
  | _ -> false

and breaks_out (code : Ast.statement) =
  let inside codes = List.exists breaks_out codes in
  match code with
  | Break None -> true
  | If (_, yes, no) -> breaks_out yes || breaks_out no
  | Block_statement inner -> inside inner.statements
  | Labelled (_, body) -> breaks_out body
  | Try { block; handler; finalizer } ->
    inside block.statements
    || (match handler with Some clause -> inside clause.body.statements | None -> false)
    || (match finalizer with Some final -> inside final.statements | None -> false)
  | _ -> false

and breaks_label (code : Ast.statement) label =
  let inside codes = List.exists (fun each -> breaks_label each label) codes in
  match code with
  | Break (Some named) -> named = label
  | If (_, yes, no) -> breaks_label yes label || breaks_label no label
  | While loop -> breaks_label loop.body label
  | For loop -> breaks_label loop.body label
  | For_of loop -> breaks_label loop.body label
  | Block_statement inner -> inside inner.statements
  | Try { block; handler; finalizer } ->
    inside block.statements
    || (match handler with Some clause -> inside clause.body.statements | None -> false)
    || (match finalizer with Some final -> inside final.statements | None -> false)
  | Switch switch -> List.exists (fun (each : Ast.case) -> inside each.statements) switch.cases
  | Labelled (_, body) -> breaks_label body label
  | _ -> false

let rec returns_closure codes = List.exists statement_returns_closure codes

and statement_returns_closure (code : Ast.statement) =
  let inside (block : Ast.block) = returns_closure block.statements in
  match code with
  | Return (Function _) -> true
  | Return (Object_lit (parts, _)) -> List.exists (fun (part : Ast.object_part) -> match part with Field { value = Function _; _ } -> true | _ -> false) parts
  | If (_, yes, no) -> statement_returns_closure yes || statement_returns_closure no
  | While loop -> statement_returns_closure loop.body
  | For loop -> statement_returns_closure loop.body
  | For_of loop -> statement_returns_closure loop.body
  | Block_statement block -> inside block
  | Try { block; handler; finalizer } ->
    inside block || (match handler with Some clause -> inside clause.body | None -> false) || (match finalizer with Some final -> inside final | None -> false)
  | Switch switch -> List.exists (fun (each : Ast.case) -> returns_closure each.statements) switch.cases
  | Labelled (_, body) -> statement_returns_closure body
  | _ -> false

let self_name (definition : Ast.function_definition) =
  match definition.statements with Declare (Self_name, [ { pattern = Leaf (To_name (name, _, _)); _ } ]) :: _ -> Some name | _ -> None

let class_part_name local =
  let drop prefix text = if String.starts_with ~prefix text then Some (String.sub text (String.length prefix) (String.length text - String.length prefix)) else None in
  match drop "#methods " local with Some class_name -> Some class_name | None -> drop "#construct " local

(* A function, named: how many parameters it declares, when they are
   plain names (no rest, pattern or default); and, with no result type,
   whether it makes closures, and its body, which says whether it returns
   a value ([is_valueless]). *)
let named_function_noted (state : State.t) variable (signature : Typing_shapes.function_types) (definition : _ Ast.function_shape) =
  (match definition.parameters.binding with
   | Plain -> Hashtbl.replace state.parameter_counts variable (List.length definition.parameters.names)
   | Patterned _ -> ());
  if signature.result = Untyped_result then begin
    if returns_closure definition.statements then Hashtbl.replace state.closure_makers variable ();
    Hashtbl.replace state.untyped_bodies variable definition.statements
  end

(* Whether every value a body's `return`s give meets [gives], its nested
   functions' aside. *)
let rec returns_only (gives : Ast.expression -> bool) codes : bool = List.for_all (statement_returns_only gives) codes

and statement_returns_only gives (code : Ast.statement) : bool =
  let inside (block : Ast.block) = returns_only gives block.statements in
  match code with
  | Return value -> gives value
  | If (_, yes, no) -> statement_returns_only gives yes && statement_returns_only gives no
  | While loop -> statement_returns_only gives loop.body
  | For loop -> statement_returns_only gives loop.body
  | For_of loop -> statement_returns_only gives loop.body
  | Block_statement block -> inside block
  | Try { block; handler; finalizer } ->
    inside block && (match handler with Some clause -> inside clause.body | None -> true) && (match finalizer with Some final -> inside final | None -> true)
  | Switch switch -> List.for_all (fun (each : Ast.case) -> returns_only gives each.statements) switch.cases
  | Labelled (_, body) -> statement_returns_only gives body
  | _ -> true

(* Whether a named function with no result type returns no value: each of
   its `return`s gives none (`return;`) or passes on a call of a function
   that returns none, its `: void` written or found here. A function met
   again inside its own question returns what its other returns give. So
   the answer is whether no `return` giving a value is reachable through
   the calls passed on, and each function's is settled once
   (state.valueless_settled, the x25 review's G1: asked again at each link,
   a chain of N functions passing a call on cost N^2): a No at once (what
   it reached stays reachable), a Yes once its question closed having met
   no question opened before its own (an open one's answer was assumed). *)
let valueless_asked (state : State.t) (asked : [ `Function of Binding.t | `Body of Ast.statement list ]) : bool =
  (* The functions whose question is open, a table (the scan-in-walk lint),
     each by its depth: added while its returns are asked, removed after;
     [earliest], the shallowest open question the walk has met since it was
     last reset. *)
  let visiting = Hashtbl.create 8 in
  let earliest = ref max_int in
  let rec valueless variable =
    match Hashtbl.find_opt state.valueless_settled variable with
    | Some answer -> answer
    | None -> (
      match Hashtbl.find_opt visiting variable with
      | Some depth -> earliest := min !earliest depth; true
      | None -> (
        match Hashtbl.find_opt state.untyped_bodies variable with
        | None -> false
        | Some statements ->
          let depth = Hashtbl.length visiting in
          let outer = !earliest in
          earliest := max_int;
          Hashtbl.replace visiting variable depth;
          let answer = returns_only gives_none statements in
          Hashtbl.remove visiting variable;
          if (not answer) || !earliest >= depth then Hashtbl.replace state.valueless_settled variable answer;
          earliest := min outer !earliest;
          answer))
  and gives_none (value : Ast.expression) =
    match value with
    | Undefined -> true
    | Call { callee = Name (_, Local { binding = callee; _ }, _); _ } -> (
      match State.variable_binding state callee with
      | Callable { result = Void_result; _ } -> true
      | Callable { result = Untyped_result; _ } -> valueless callee
      | _ -> false)
    | _ -> false
  in
  match asked with `Function variable -> valueless variable | `Body statements -> returns_only gives_none statements

let is_valueless state variable : bool = valueless_asked state (`Function variable)

(* Whether a body with no result type returns no value, as [is_valueless]
   asks of a named function's: the walk's answer for an unnamed one too
   (a function's own call inside it is met as any other); each call it
   passes on is answered once (state.valueless_settled). *)
let is_body_valueless state statements : bool = valueless_asked state (`Body statements)

let edits_span (span : Ast.span) : Edits.span = { start = span.start_offset; stop = span.end_offset }

(* An operator's operand: written code; a place a write has already
   walked, read again (its text, its first place, its read and where its
   walk left [here]); or a step's 1, an integer literal. *)
type operand =
  | Code of Ast.expression
  | Walked of { text : string Lazy.t; place : Lexer.source_position; read : want -> known; walk_end : Lexer.source_position option }
  | Step_one
  | Code_walked of { code : Ast.expression; known : known; walk_end : Lexer.source_position option }  (* code walked already, down a spine *)

let operand_text = function Code code | Code_walked { code; _ } -> spelling code | Walked { text; _ } -> Lazy.force text | Step_one -> "1"

let operand_place operand fallback =
  match operand with Code code | Code_walked { code; _ } -> start_place code fallback | Walked { place; _ } -> place | Step_one -> fallback

let operand_code = function Code code | Code_walked { code; _ } -> Some code | Walked _ | Step_one -> None

(* A local a write reads: its name read where the operation reads it. *)
let name_operand (state : Typing_state.t) ~local ~slot ~name_at =
  Walked { text = lazy local; place = name_at; read = (fun want -> Typing_reads.name_read state ~local ~slot ~at:name_at ~want); walk_end = None }

(* A field a write reads: where its object starts, and where the object's
   walk left [here]. *)
type field_read = { place : Lexer.source_position; walk_end : Lexer.source_position option }

(* Whether a call's callee is a method of its receiver's value, which the
   walk reads after the receiver: not `Math`'s, `Array.isArray` or the
   builtins that read their arguments alone. *)
let is_method_callee (receiver : Ast.expression) key : bool =
  match receiver with
  | Name ("Math", Global _, _) -> false
  | Name ("Array", Global _, _) when key = "isArray" -> false
  | Name (("console" | "JSON" | "String" | "Number"), Global _, _) -> false
  | _ -> true

let site_kept state operation position known = State.add_operation_shape state operation position known

let numeric_want (want : want) = match want with Want shape when Typing_shapes.is_numeric shape -> Some shape | _ -> None

(* ---- settle: a literal operand typed once its sibling decides ---- *)

(* A literal part's bucket in settle's table: an operator's own offset, a
   ternary's test's start (-1 for a test the tree doesn't place). *)
let literal_bucket (code : Ast.expression) =
  match code with
  | Binary { position; _ } | Unary { position; _ } -> position.offset
  | Conditional (test, _, _) -> ( match first_place test with Some place -> place.offset | None -> -1)
  | _ -> invalid_arg "Typing_walk.literal_bucket: no literal part of settle's table"

(* Where an operand's free walk left [here]: an operator's, as recorded
   when it was walked; a ternary's or a logical's, from its parts; None
   when the walk entered no node that sets it. *)
let rec free_end (state : State.t) (code : Ast.expression) =
  match code with
  | Binary _ | Unary _ -> State.literal_end state ~bucket:(literal_bucket code) code
  | Logical (_, left, right) -> ( match free_end state right with Some _ as found -> found | None -> free_end state left)
  | Conditional (_, yes, no) -> (
    match free_end state no with
    | Some _ as found -> found
    | None -> ( match free_end state yes with Some _ as found -> found | None -> State.literal_end state ~bucket:(literal_bucket code) code))
  | _ -> None

let here_replayed (state : State.t) = function Some place -> State.move_here state place | None -> ()

(* ---- the walk ---- *)

let rec place_held ?(is_consumed = false) ~is_key_place (state : State.t) ~code ~place ~shape =
  let at = start_place code state.here in
  let known = if is_consumed then consumed state code (Want shape) else expression state code (Want shape) in
  fit_checked ~is_key_place state ~code ~place ~shape ~at known

(* An array a place reads the items of and keeps no array of (a spread's):
   written out, no ArrayLit site is kept for it; any other value is walked
   as an expression. *)
and consumed state code want =
  match code with Array_lit (items, at) -> array_type state ~items ~at ~want ~is_kept:false | _ -> expression state code want

(* A value walked with its place's want, held to the place's type. *)
and fit_checked ~is_key_place (state : State.t) ~code ~place ~shape ~at (known : known) =
  let fitted =
    match (known, shape) with
    | Declared (Instance child), Kava_types.Instance ancestor when Class_table.descends state.classes ~child ~ancestor -> Declared shape
    | _ -> known
  in
  if not (Typing_shapes.is_fit fitted shape) then
    match Typing_texts.fit_refusal fitted { text = spelling code; is_division = is_quotient code; place; shape; is_key_place } with Some why -> State.refused state at why | None -> ()

and argument_held state ~code ~place ~shape ~is_rest =
  if not is_rest then place_held ~is_key_place:false state ~code ~place ~shape
  else
    (* An array passed whole to a rest is refused with the rest's fix; any
       other value is held as at any typed place. One walk either way. *)
    let at = start_place code state.here in
    match expression state code (Want shape) with
    | Declared (Array_of item) -> State.refused state at (Typing_texts.rest_array_refusal ~text:(spelling code) ~array:(Array_of item) ~place shape)
    | known -> fit_checked ~is_key_place:false state ~code ~place ~shape ~at known

and free state code = expression state code Free

and untyped_read (state : State.t) ~(values : Ast.element list) ~place =
  let here = state.here in
  Long_lists.map
    (fun (element : Ast.element) ->
      let value = match element with Single single -> single | Spread (spread, _) -> spread in
      let known = free state value in
      Typing_locals.kept_typed state ~known ~text:(fun () -> spelling value) ~place ~at:(fun () -> start_place value here);
      known)
    values

and untyped_reached state ~values ~place = ignore (untyped_read state ~values ~place)

and elements_walked state (items : Ast.element list) =
  List.iter (fun (item : Ast.element) -> match item with Single value | Spread (value, _) -> ignore (free state value)) items

(* A value whose walk discards it: a call's value is read by nothing. *)
and discarded (state : State.t) (code : Ast.expression) =
  let outer = state.discarded_call in
  state.discarded_call <- (match plain_chain (match code with Chain inner -> inner | _ -> code) with Call { position; _ } -> Some position.offset | _ -> None);
  let known = free state code in
  state.discarded_call <- outer;
  known

and expression (state : State.t) (code : Ast.expression) (want : want) : known =
  let known = expression_walked state code want in
  (match code with Call { position; _ } when state.discarded_call <> Some position.offset -> void_value_refused state code known | _ -> ());
  known

and expression_walked (state : State.t) (code : Ast.expression) (want : want) : known =
  match code with
  | Number (value, spelling, at) -> Typing_reads.literal state ~at ~value ~spelling ~want
  | Text _ -> made_text state
  | Template (_, parts, _) ->
    let here = state.here in
    List.iter
      (fun part ->
        let known = free state part in
        Typing_arguments.operands_coerced state ~site:Slot ~operands:[ (part, known) ] ~at:(start_place part here))
      parts;
    made_text state
  | Boolean _ -> Plain Boolean
  | Null -> unknown (Named "null") Fits_no_type
  | Undefined -> unknown (Named "undefined") Fits_no_type
  | Name (local, slot, at) -> Typing_reads.name_read state ~local ~slot ~at ~want
  | Array_lit (items, at) -> array_type state ~items ~at ~want ~is_kept:true
  | Object_lit (parts, _) -> object_type state ~parts ~want
  | Unary { operator; operand; position; span } ->
    let known = unary state ~operator ~operand ~at:position ~span ~want in
    if known = Literal then State.literal_end_kept state ~bucket:position.offset code state.here;
    site_kept state Unary_operation position known;
    known
  | Binary _ | Member _ | Index _ | Logical _ -> spine state code want
  | Call { callee = Member { receiver = New (Name ("Array", Global _, name_at), [ Single length ], _); key = "fill"; _ }; arguments = [ Single value ]; position; span } ->
    array_filled state ~code ~name_at ~length ~value ~position ~span ~want
  | Call { callee = Member { receiver; key; _ }; _ } when is_method_callee receiver key -> spine state code want
  | Conditional (test, yes, no) ->
    (* Where the test's walk left [here], if it moved it: settle replays
       it, and replays nothing for a test that moves nothing. *)
    let _, test_end = walked_end state (fun () -> free state test) in
    let before = state.narrowed in
    let proof = Typing_narrowing.proves state test in
    state.narrowed <- Typing_narrowing.refined before proof.when_true;
    let yes_known = expression state yes want in
    let after_yes = state.narrowed in
    state.narrowed <- Typing_narrowing.refined before proof.when_false;
    let otherwise_known = expression state no want in
    state.narrowed <- Typing_narrowing.joined after_yes state.narrowed;
    let known = either state ~left:yes ~left_known:yes_known ~right:no ~right_known:otherwise_known ~want ~operator:Conditional_join in
    (match (known, test_end) with Literal, Some test_end -> State.literal_end_kept state ~bucket:(literal_bucket code) code test_end | _ -> ());
    known
  | Assign { target; operator; value; position; operator_position; span } -> assignment_type state ~target ~operator ~value ~at:position ~operator_at:operator_position ~span
  | Update { target; step; fixity; position; operator_position; span } -> update state ~target ~step ~fixity ~at:position ~operator_at:operator_position ~span
  | Call { callee; arguments; position; span } ->
    let known = call_type state ~code ~callee ~arguments ~at:position ~span:(edits_span span) in
    site_kept state Call position known;
    known
  | Optional_member _ | Optional_index _ | Optional_call _ -> expression state (plain_chain code) want
  | Chain inner -> expression state (plain_chain inner) want
  | Function definition when definition.form = Makes_instances -> unknown Unnamed Is_class
  | Function definition -> (
    match self_name definition with
    | Some self_name ->
      State.refused state definition.position (Typing_texts.named_function_expression_refusal self_name);
      unknown Unnamed Is_function
    | None ->
      let signature = State.signature_at state definition.position in
      if State.has_typed_parameter signature && state.in_class = None then State.refused state definition.position Typing_texts.function_taken_refusal;
      State.function_met state definition;
      unknown Unnamed Is_function)
  | Destructure (pattern, value, destructured_at) -> (
    let value_known = free state value in
    List.iter (fun variable -> state.narrowed <- Typing_narrowing.killed state.narrowed variable) (Typing_narrowing.assigned [ Expression code ]);
    match value_known with
    | Declared shape ->
      take_apart state ~pattern ~shape ~at:destructured_at ~is_loop_head:false;
      unknown Unnamed Destructuring
    | _ ->
      pattern_unknown state pattern Given_by_pattern;
      unknown Unnamed Destructuring)
  | New (Name (class_name, _, name_at), arguments, _) when State.is_typed_class state class_name ->
    let signature = State.constructor_types state class_name in
    ignore (direct_call state ~function_name:class_name ~signature ~arguments ~at:name_at);
    Declared (Instance class_name)
  (* A Map or a Set made: as its type argument says, `new Map<K, V>(...)`,
     kept at its `new` for the backends where no typed place gives it; else
     as its place wants. *)
  | New (Name (("Map" | "Set"), Global _, name_at), _, new_at) -> (
    match Hashtbl.find_opt state.typed_makes name_at.offset with
    | Some made ->
      let known = collection_made state code (Want made) in
      site_kept state Call new_at known;
      known
    | None -> collection_made state code want)
  (* `new Array(n)` not filled (array_filled reads the filled one): its
     items are holes. With its item type written, it is refused where it is
     made; without, it has no type, and a typed place it reaches names the
     filled form. *)
  | New (Name ("Array", Global _, name_at), arguments, _) -> (
    elements_walked state arguments;
    match Hashtbl.find_opt state.typed_makes name_at.offset with
    | Some (Array_of item) ->
      State.refused state name_at (Typing_texts.array_holes_refusal item);
      unknown (Written code) Array_holes
    | _ -> unknown (Written code) Array_holes)
  | New (callee, arguments, _) -> untyped_new state ~code ~callee ~arguments
  | Instance (_, methods) ->
    ignore (free state methods);
    unknown Unnamed Is_instance
  | Instance_of (value, _, _, _) ->
    ignore (free state value);
    Plain Boolean

(* A left spine walked by a loop, never by the stack: a chain of operators,
   members, items and method calls is walked down to its foot, then each
   node's work after its left part is done on the way back up, in the
   order the recursive walk does it. A node records what the recursive
   walk reads before its left part: [here], and the moves so far, so the
   operation knows where its left part's walk left [here]. *)
and spine (state : State.t) (code : Ast.expression) (want : want) : known =
  let rec descend (code : Ast.expression) want frames =
    match code with
    | Binary { left; position; _ } ->
      State.move_here state position;
      descend left Free ((code, want, state.here_moves, state.here) :: frames)
    | Member { receiver; _ } | Index { receiver; _ } -> descend receiver Free ((code, want, state.here_moves, state.here) :: frames)
    | Logical (_, left, _) -> descend left want ((code, want, state.here_moves, state.here) :: frames)
    | Call { callee = Member { receiver; key; _ }; position; _ } when is_method_callee receiver key ->
      State.move_here state position;
      descend receiver Free ((code, want, state.here_moves, state.here) :: frames)
    | foot -> (expression state foot want, frames)
  in
  let foot_known, frames = descend code want [] in
  List.fold_left
    (fun (left_known : known) ((node : Ast.expression), want, moves, here) ->
      let walk_end = if state.here_moves > moves then Some state.here else None in
      match node with
      | Binary { operator; left; right; position; span } ->
        let known =
          binary state ~operator ~left:(Code_walked { code = left; known = left_known; walk_end }) ~right:(Code right) ~at:position ~span ~want ~trap:`Operator
        in
        if known = Literal then State.literal_end_kept state ~bucket:position.offset node state.here;
        known
      | Member { receiver; key; position; _ } ->
        let known = member_known state ~code:node ~receiver ~key ~here left_known in
        site_kept state Member_read position known;
        known
      | Index { receiver; key; position; span } ->
        let known = index_known state ~code:node ~receiver ~key ~at:position ~span ~here left_known in
        site_kept state Index_read position known;
        known
      | Call { callee = Member { receiver; key; _ }; arguments; position; span } ->
        let known = method_call ~receiver_known:left_known state ~code:node ~receiver ~method_name:key ~arguments ~at:position ~span:(edits_span span) in
        site_kept state Call position known;
        known
      | Logical (logical, left, right) ->
        let before = state.narrowed in
        let proof = Typing_narrowing.proves state left in
        (match logical with
         | And -> state.narrowed <- Typing_narrowing.refined before proof.when_true
         | Or -> state.narrowed <- Typing_narrowing.refined before proof.when_false
         | Nullish -> ());
        let right_known = expression state right want in
        state.narrowed <- Typing_narrowing.joined before state.narrowed;
        let operator = match logical with And -> And_join | Or -> Or_join | Nullish -> Nullish_join in
        either state ~left ~left_known ~right ~right_known ~want ~operator
      | _ -> invalid_arg "Typing_walk.spine: a frame of no spine node")
    foot_known frames

(* An item read, its array walked. *)
and index_known (state : State.t) ~code ~receiver ~key ~at ~span ~here (object_known : known) =
  (* An item read inside an accepted loan is lent, not shared (B): the
     ownership rules' one predicate, Ownership_loans. *)
  let is_loan : bool = Hashtbl.mem state.loans at.offset in
  (match object_known with
   | Declared (Array_of item) when (not is_loan) && not (Typing_shapes.is_read_by_index item) ->
     let is_bare_loan : bool = Hashtbl.mem state.bare_items at.offset in
     State.said_refused state (start_place receiver here) (Typing_texts.shared_item_refusal ~text:(spelling code) ~is_bare_loan (Array_of item))
   | _ -> ());
  let key_known = free state key in
  Typing_arguments.operands_coerced state ~site:Key ~operands:[ (key, key_known) ] ~at;
  Typing_reads.item_read state ~code ~object_known ~key ~key_known ~at ~span:(edits_span span) ~is_loan

(* A pattern that takes a typed value apart: refused when a part could
   change in place; its names unknown, but a top-level rest of an array (a
   fresh copy of the array's type, a Rest site at its name) and, in a
   loop's head, an item named with a literal default of the item type; a
   typed instance's method taken out is refused. *)
and take_apart (state : State.t) ~(pattern : Ast.pattern) ~shape ~at ~is_loop_head =
  let has_changeable_part : bool =
    match shape with
    | Array_of item -> Typing_shapes.is_changeable item
    | Record fields -> List.exists (fun (_, field) -> Typing_shapes.is_changeable field) fields
    | _ -> false
  in
  if has_changeable_part then State.refused state at (Typing_texts.changeable_parts_refusal shape)
  else
    match shape with
    | Union union -> State.refused state at (Typing_texts.union_taken_apart_refusal union)
    | _ ->
    match (shape, pattern) with
    | Array_of item, Array_pattern (items, rest) -> (
      List.iter
        (fun (each : Ast.array_item) ->
          match each with
          | Item { pattern = Leaf (To_name (_, slot, name_at)); default = Some default } when is_loop_head && Typing_shapes.is_literal_default default item -> (
            match slot with
            | Local { binding = variable; _ } ->
              State.with_declared state name_at variable;
              State.bound state variable (Local (Declared item))
            | _ -> ())
          | Item { pattern = inner; _ } -> pattern_unknown state inner Taken_apart
          | Hole -> ())
        items;
      match rest with
      | Some (Leaf (To_name (_, slot, name_at))) ->
        (match slot with
         | Local { binding = variable; _ } ->
           State.with_declared state name_at variable;
           State.bound state variable (Local (Declared shape))
         | _ -> ());
        site_kept state Rest_copy name_at (Declared shape)
      | Some inner -> pattern_unknown state inner Taken_apart
      | None -> ())
    | Instance class_name, Object_pattern (properties, _) -> (
      match List.find_opt (fun (property : Ast.property_pattern) -> Class_table.inherited_method state.classes ~class_name property.key <> None) properties with
      | Some property -> State.refused state at (Typing_texts.method_taken_refusal ~key:property.key class_name)
      | None -> pattern_unknown state pattern Taken_apart)
    | _ -> pattern_unknown state pattern Taken_apart

(* A pattern writes no place of a typed value: its object's walk, and a
   refusal when the object is typed. *)
and pattern_place_held (state : State.t) ~target ~receiver ~key =
  let here = state.here in
  let known = free state receiver in
  Option.iter (fun key -> ignore (free state key)) key;
  match known with
  | Declared shape -> State.refused state (start_place receiver here) (Typing_texts.pattern_place_refusal ~written:(Expression_text.target_spelling target) ~target shape)
  | _ -> ()

(* A record update's spread, `{ ...a, f: v }`: exactly the record type the
   place wants, no field of it changeable. Gives the fields it wrote. *)
and record_updated (state : State.t) ~spread ~fields ~at =
  let known = free state spread in
  let record = Kava_types.Record fields in
  let text = spelling spread in
  (match (known, List.find_opt (fun (_, field) -> Typing_shapes.is_changeable field) fields) with
   | Declared found, None when found = record -> ()
   | Declared found, Some (field_name, _) when found = record -> State.refused state at (Typing_texts.shared_field_refusal ~text ~field_name)
   | Declared found, _ -> State.refused state at (Typing_texts.other_record_refusal ~text found record)
   | _ ->
     let said =
       match Typing_texts.fit_refusal known { text; is_division = is_quotient spread; place = "the record it updates"; shape = record; is_key_place = false } with
       | Some why -> why
       | None -> Typing_texts.unrecorded_text ~text record
     in
     State.refused state at (Typing_texts.record_spread_refusal said));
  Long_lists.map fst fields

and pattern_unknown (state : State.t) pattern why =
  List.iter
    (fun (leaf : Ast.target) ->
      match leaf with
      | To_name (local, Local { binding = variable; _ }, at) -> (
        match Hashtbl.find_opt state.bindings variable with
        | None -> State.bound state variable (Local (unknown (Named local) why))
        | Some binding -> (
          match State.write_rule binding with
          | `Held shape | `Inferred shape -> State.refused state at (Typing_texts.pattern_write_refusal local shape)
          | _ -> ()))
      | To_name _ -> ()
      | To_member (receiver, _) -> pattern_place_held state ~target:leaf ~receiver ~key:None
      | To_index { receiver; key; _ } -> pattern_place_held state ~target:leaf ~receiver ~key:(Some key))
    (pattern_leaves pattern)

and member_known (state : State.t) ~code ~receiver ~key ~here (known : known) =
  match (known, key) with
  | Declared Text, "length" -> Declared (Whole I64)
  | Plain Text, "length" -> Plain (Whole I64)
  | Declared (Array_of _), "length" -> Declared (Whole I64)
  | Plain (Array_of _), "length" -> Plain (Whole I64)
  | Declared (Map_of _), "size" | Declared (Set_of _), "size" -> Declared (Whole I64)
  | Declared (Union union), "tag" ->
    (match code with Ast.Member { position; _ } -> Hashtbl.replace state.tag_reads position.offset union | _ -> ());
    Declared Text
  | Declared (Union union), _ -> union_field state ~code ~receiver ~key ~here union
  | Declared (Instance class_name), _ -> instance_member state ~receiver ~class_name ~key ~called:None ~text:(fun () -> spelling code)
  | Declared (Record fields as record), _ -> (
    match List.assoc_opt key fields with
    | Some field -> Declared field
    | None ->
      State.refused state (start_place receiver here) (Typing_texts.field_missing_refusal ~object_text:(spelling receiver) record key);
      unknown (Written code) Refused)
  | _ -> (
    match receiver with
    | Name ("Math", Global _, _) -> Plain Number
    | Name ("process", Undeclared, _) when key = "argv" -> Declared (Array_of Text)
    | _ -> (
      match known with
      | Unknown { why = Integer_literals_alone; _ } -> unknown (Written receiver) Integer_literals_alone
      | Unknown { subject; why = Untyped_object_literal } -> unknown subject Untyped_object_literal
      | Unknown { why = Item_of_untyped_array array; _ } -> unknown (Written code) (Field_of_untyped_item array)
      | _ -> unknown (Written code) Untyped_property))

(* A union's field `u.k` past its tag: read only through a name a test
   narrowed to variants that all have `k` at one type (Typing_narrowing). *)
and union_field (state : State.t) ~code ~receiver ~key ~here (union : Kava_types.union) =
  let at = start_place receiver here in
  let refuse why =
    State.refused state at why;
    unknown (Written code) Refused
  in
  let having = List.filter (fun (v : Kava_types.variant) -> List.mem_assoc key v.payload) union.variants in
  if having = [] then refuse (Typing_texts.union_field_missing_refusal ~text:(spelling code) ~key union)
  else
    match receiver with
    | Name (local, Local { binding; _ }, _) when Typing_narrowing.is_narrowable state binding -> (
      let tags = Typing_narrowing.tags_now state binding union in
      let fields = Long_lists.map (fun tag -> Option.bind (Kava_types.tagged_variant union tag) (fun (v : Kava_types.variant) -> List.assoc_opt key v.payload)) tags in
      match fields with
      | Some first :: rest when List.for_all (fun field -> match field with Some each -> Kava_types.equal each first | None -> false) rest -> Declared first
      | _ when List.length having = List.length union.variants ->
        refuse (Typing_texts.union_field_types_refusal ~text:(spelling code) ~local ~key union)
      | _ -> refuse (Typing_texts.union_unnarrowed_refusal ~text:(spelling code) ~local ~key ~having union))
    | Name (local, _, _) -> refuse (Typing_texts.union_closure_written_refusal ~text:(spelling code) ~local)
    | _ -> refuse (Typing_texts.union_path_refusal ~text:(spelling code) ~receiver_text:(spelling receiver) ~key)

(* A typed instance's member, read or called; a refusal's place is the
   receiver's, or, for one the tree doesn't place, where the receiver's
   walk left [here], as the Roc's (KavaTypingExpressions.instance_member
   is given the walk after the receiver). *)
and instance_member (state : State.t) ~receiver ~class_name ~key ~called ~text =
  let here = state.here in
  let at = start_place receiver here in
  match (Class_table.field_type state.classes ~class_name key, Class_table.inherited_method state.classes ~class_name key, called) with
  | Some field, _, None -> Declared field
  | _, Some (place : Class_table.method_place), Some arguments ->
    let signature = State.signature_at state place.position in
    direct_call state ~function_name:(class_name ^ "." ^ key) ~signature ~arguments ~at
  | _, Some _, None ->
    State.refused state at (Typing_texts.method_value_refusal ~text:(text ()) class_name);
    unknown (Named (text ())) Refused
  | Some _, None, Some arguments ->
    elements_walked state arguments;
    State.refused state at (Typing_texts.field_called_refusal ~text:(text ()) ~key class_name);
    unknown (Named (text ())) Refused
  | None, None, Some arguments ->
    elements_walked state arguments;
    State.refused state at (Typing_texts.method_missing_refusal ~text:(text ()) ~key class_name);
    unknown (Named (text ())) Refused
  | None, None, None ->
    State.refused state at (Typing_texts.field_undeclared_refusal ~text:(text ()) ~key class_name);
    unknown (Named (text ())) Refused

and array_type (state : State.t) ~items ~at ~want ~is_kept =
  match want with
  | Want (Array_of item) ->
    items_held state ~items ~item ~place:("this " ^ Typing_shapes.written_name (Array_of item) ^ "'s item") ~is_key_place:false;
    let known = Declared (Array_of item) in
    if is_kept then site_kept state Array_literal at known;
    known
  | _ -> (
    let given = untyped_read state ~values:items ~place:Enclosing_array in
    match Typing_reads.agreed_item items given with
    | Agreed item -> Plain (Array_of item)
    | Literals_alone -> unknown Unnamed Integer_literals_alone
    | Disagreed -> unknown Unnamed Untyped_array_literal)

(* An array literal's items, each held to [item] at [place]; a spread's
   whole array held to [item]'s array. *)
and items_held (state : State.t) ~(items : Ast.element list) ~item ~place ~is_key_place =
  List.iter
    (fun (element : Ast.element) ->
      match element with
      | Single value -> place_held ~is_key_place state ~code:value ~place ~shape:item
      | Spread (value, _) -> place_held ~is_consumed:true ~is_key_place:false state ~code:value ~place:"this spread" ~shape:(Array_of item))
    items

(* A typed Map's source pairs, each `[key, value]` written out: the key
   held to [key] at a key place, the value to [value]. Any other item is
   refused, since its parts' types aren't known. *)
and pairs_held (state : State.t) ~(pairs : Ast.element list) ~key ~value =
  let map = Kava_types.Map_of (key, value) in
  let map_name = Typing_shapes.written_name map in
  List.iter
    (fun (element : Ast.element) ->
      match element with
      | Single (Array_lit ([ Single key_code; Single value_code ], _)) ->
        place_held ~is_key_place:true state ~code:key_code ~place:("the " ^ map_name ^ "'s key") ~shape:key;
        place_held ~is_key_place:false state ~code:value_code ~place:("the " ^ map_name ^ "'s value") ~shape:value
      | Single pair ->
        let at = start_place pair state.here in
        ignore (free state pair);
        State.refused state at (Typing_texts.map_pair_refusal ~text:(spelling pair) map)
      | Spread (pair, _) ->
        let at = start_place pair state.here in
        ignore (free state pair);
        State.refused state at (Typing_texts.map_source_refusal ~text:("..." ^ spelling pair) map))
    pairs

and object_type (state : State.t) ~(parts : Ast.object_part list) ~want =
  match want with
  | Want (Union union as shape) -> (
    let here = state.here in
    let refuse why =
      List.iter (fun (part : Ast.object_part) -> match part with Field property -> ignore (free state property.value) | Object_spread (value, _) -> ignore (free state value)) parts;
      State.refused state here why;
      Declared shape
    in
    match parts with
    | Field { key = "tag"; value = Text tag } :: rest when List.for_all (fun (part : Ast.object_part) -> match part with Field _ -> true | Object_spread _ -> false) rest -> (
      match Kava_types.tagged_variant union tag with
      | Some variant -> (
        let keys = List.filter_map (fun (part : Ast.object_part) -> match part with Field property -> Some property.key | Object_spread _ -> None) rest in
        match (List.find_opt (fun (name, _) -> not (List.mem name keys)) variant.payload, List.find_opt (fun key -> not (List.mem_assoc key variant.payload)) keys) with
        | Some (lacking, _), _ -> refuse (Typing_texts.union_field_lacking_refusal ~tag ~key:lacking union)
        | None, Some extra -> refuse (Typing_texts.union_field_extra_refusal ~tag ~key:extra union)
        | None, None ->
          ignore (object_type state ~parts:rest ~want:(Want (Record variant.payload)));
          Declared shape)
      | None -> refuse (Typing_texts.union_tag_missing_refusal ~tag union))
    | _ -> refuse (Typing_texts.union_literal_refusal union))
  | Want (Record fields as record) ->
    let here = state.here in
    let written = Hashtbl.create 8 in
    (* The record's fields by name, the first of a name kept as
       List.assoc_opt would find it, and its name spelled once: a literal
       of n fields costs n, where a scan and a spelling a field cost n^2. *)
    let by_name = Hashtbl.create (List.length fields) in
    List.iter (fun (name, field) -> if not (Hashtbl.mem by_name name) then Hashtbl.replace by_name name field) fields;
    let record_name = Typing_shapes.written_name record in
    List.iteri
      (fun index (part : Ast.object_part) ->
        match part with
        | Field property -> (
          match Hashtbl.find_opt by_name property.key with
          | Some field ->
            Hashtbl.replace written property.key ();
            place_held ~is_key_place:false state ~code:property.value ~place:("`" ^ record_name ^ "`'s field `" ^ property.key ^ "`") ~shape:field
          | None ->
            let at = start_place property.value state.here in
            ignore (free state property.value);
            State.refused state at (Typing_texts.extra_field_refusal ~key:property.key record))
        | Object_spread (value, spread_at) when index = 0 -> List.iter (fun field_name -> Hashtbl.replace written field_name ()) (record_updated state ~spread:value ~fields ~at:spread_at)
        | Object_spread (value, spread_at) ->
          ignore (free state value);
          State.refused state spread_at Typing_texts.later_spread_refusal)
      parts;
    List.iter (fun (field_name, _) -> if not (Hashtbl.mem written field_name) then State.refused state here (Typing_texts.lacking_field_refusal ~field_name record)) fields;
    Declared record
  | _ ->
    let here = state.here in
    List.iter
      (fun (part : Ast.object_part) ->
        let value = match part with Field property -> property.value | Object_spread (spread, _) -> spread in
        let known = free state value in
        Typing_locals.kept_typed state ~known ~text:(fun () -> spelling value) ~place:Enclosing_object ~at:(fun () -> start_place value here))
      parts;
    unknown Unnamed Untyped_object_literal

(* The type two values agree on, of `&&`, `||`, `??` or `?:`. *)
and either (state : State.t) ~left ~left_known ~right ~right_known ~want ~operator =
  match (left_known, right_known) with
  | Literal, Literal -> (
    match numeric_want want with
    | Some shape ->
      ignore (settle state left shape);
      ignore (settle state right shape);
      Declared shape
    | None -> Literal)
  | Literal, Declared shape when Typing_shapes.is_numeric shape ->
    ignore (settle state left shape);
    right_known
  | Declared shape, Literal when Typing_shapes.is_numeric shape ->
    ignore (settle state right shape);
    left_known
  | _ -> (
    let joined = Typing_locals.join left_known right_known in
    let place_of_side side = start_place side state.here in
    Typing_locals.joined_kept state ~side:left ~known:left_known ~other:right ~other_known:right_known ~joined ~operator ~start_place:place_of_side;
    Typing_locals.joined_kept state ~side:right ~known:right_known ~other:left ~other_known:left_known ~joined ~operator ~start_place:place_of_side;
    match joined with
    | Unknown _ -> (
      match (left_known, right_known) with
      | Unknown { subject; why }, _ -> Typing_reads.side_unknown left ~subject ~why
      | _, Unknown { subject; why } -> Typing_reads.side_unknown right ~subject ~why
      | _ -> unknown Unnamed Sides_differ)
    | agreed -> agreed)

(* A literal operand typed [shape] once its sibling decides, as the Roc's
   second walk types it (the U4/U5 design's 4.2): each node of the literal
   part visited once, [here] set where that walk sets it. *)
and settle (state : State.t) (code : Ast.expression) shape : known =
  let want = Want shape in
  match code with
  | Number (value, spelling, at) -> Typing_reads.literal state ~at ~value ~spelling ~want
  | Name (local, slot, at) -> Typing_reads.name_read state ~local ~slot ~at ~want
  | Unary { operator; operand; position; span } ->
    State.move_here state position;
    let known =
      match (operator, operand) with
      | Negate, Number (value, spelling, at) -> Typing_reads.literal state ~at ~value:(-.value) ~spelling ~want
      | Negate, _ ->
        let known = settle state operand shape in
        signed state ~operand ~known ~at:position ~span
      | Bit_not, _ ->
        let known = settle state operand shape in
        bit_not state ~operand ~known ~at:position
      | _ -> invalid_arg "Typing_walk.settle: a unary operator no literal part holds"
    in
    site_kept state Unary_operation position known;
    known
  | Binary _ ->
    (* A left-deep chain by a loop: down the spine, each operator's place
       and its operands' free ends; then back up, each right operand
       settled and the operator's answer made. *)
    let rec descend (code : Ast.expression) frames =
      match code with
      | Binary { left; right; position; _ } ->
        State.move_here state position;
        here_replayed state (free_end state left);
        here_replayed state (free_end state right);
        descend left (code :: frames)
      | foot -> (settle state foot shape, frames)
    in
    let foot_known, frames = descend code [] in
    List.fold_left
      (fun _ (node : Ast.expression) ->
        match node with
        | Binary { operator; left; right; position; span } ->
          ignore (settle state right shape);
          let known = settled state ~operator ~left:(Code left) ~right:(Code right) ~at:position ~span ~shape ~is_declared:true ~trap:`Operator in
          site_kept state Binary_operation position known;
          known
        | _ -> invalid_arg "Typing_walk.settle: a frame of no operator")
      foot_known frames
  | Logical (_, left, right) ->
    ignore (settle state left shape);
    ignore (settle state right shape);
    Declared shape
  | Conditional (_, yes, no) ->
    here_replayed state (State.literal_end state ~bucket:(literal_bucket code) code);
    ignore (settle state yes shape);
    ignore (settle state no shape);
    Declared shape
  | _ -> invalid_arg "Typing_walk.settle: an expression no literal part is"

and signed (state : State.t) ~operand ~(known : known) ~at ~span =
  Typing_arguments.operands_coerced state ~site:Signed ~operands:[ (operand, known) ] ~at;
  match known with
  | Declared (Whole integer_type) ->
    State.add_trap state ~at ~span:(edits_span span) ~operator:at ~operation:(Integer_trap (Negated, integer_type));
    known
  | Declared shape when Typing_shapes.is_numeric shape -> known
  | Plain Number -> known
  | Literal -> Literal
  | _ -> unknown (Written operand) Typeless

and bit_not (state : State.t) ~operand ~(known : known) ~at =
  match known with
  | Declared (Whole I32) -> known
  | Declared shape when Typing_shapes.is_numeric shape ->
    State.refused state at (Typing_texts.bit_not_refusal ~operand shape);
    Declared (Whole I32)
  | Literal -> Literal
  | _ -> unknown Unnamed Own_bitwise

and unary (state : State.t) ~(operator : Ast.unary_operator) ~operand ~at ~span ~want =
  State.move_here state at;
  match (operator, operand) with
  | Negate, Number (value, spelling, literal_at) -> Typing_reads.literal state ~at:literal_at ~value:(-.value) ~spelling ~want
  | Negate, _ ->
    let known = expression state operand want in
    signed state ~operand ~known ~at ~span
  | Bit_not, _ ->
    let known = expression state operand want in
    bit_not state ~operand ~known ~at
  | Not, _ ->
    ignore (free state operand);
    Plain Boolean
  | Type_of, _ ->
    ignore (free state operand);
    made_text state
  | Plus, _ -> (
    let known = free state operand in
    Typing_arguments.operands_coerced state ~site:Signed ~operands:[ (operand, known) ] ~at;
    match known with Declared Number | Plain Number -> known | _ -> unknown Unnamed Own_number_conversion)

(* A binary operation, its type kept at its node: an operator's and a
   compound assignment's as a Binary, a step's as a Step. *)
and binary (state : State.t) ~operator ~left ~right ~at ~span ~want ~trap =
  let known = operation state ~operator ~left ~right ~at ~span ~want ~trap in
  (match trap with
   | `Operator | `Compound _ -> site_kept state Binary_operation at known
   | `Step _ -> site_kept state Step at known
   | `Untrapped -> ());
  known

(* An operand walked where the operation walks it: written code walked
   free, a place a write already walked read again ([here] moved where its
   walk moved it), or a step's 1, an integer literal. *)
and operand_walked (state : State.t) (operand : operand) : known =
  match operand with
  | Code code -> free state code
  | Walked { read; walk_end; _ } ->
    here_replayed state walk_end;
    read Free
  | Step_one -> Literal
  | Code_walked { known; walk_end; _ } ->
    here_replayed state walk_end;
    known

(* A literal operand typed [shape] once its sibling decides. *)
and operand_settled (state : State.t) ~at (operand : operand) shape =
  match operand with
  | Code code | Code_walked { code; _ } -> ignore (settle state code shape)
  (* A step's 1, kept at its Update's position (the step's [at]). *)
  | Step_one -> ignore (Typing_reads.literal state ~at ~value:1.0 ~spelling:Integer ~want:(Want shape))
  (* A local that starts as a literal, read again as the literal it holds. *)
  | Walked { read; _ } -> ignore (read (Want shape))

and operation (state : State.t) ~operator ~(left : operand) ~(right : operand) ~at ~span ~want ~trap =
  State.move_here state at;
  (* An agreed array literal's method's integer answer is classified as
     declared here, with the operands, so every rule after (mixed types,
     integer division, the trap) treats it as a typed array's answer
     (is_literal_array_answer). *)
  let classified operand (known : known) : known =
    match known with
    | Plain shape
      when Typing_shapes.is_integer shape && State.is_typed_code state
           && Option.fold ~none:false ~some:is_literal_array_answer (operand_code operand) ->
      Declared shape
    | _ -> known
  in
  let left_known = classified left (operand_walked state left) in
  let right_known = classified right (operand_walked state right) in
  let text () = operand_text left ^ " " ^ Expression_text.operator_spelling operator ^ " " ^ operand_text right in
  let compares = is_comparison operator in
  let place () = operand_place left at in
  let is_text (known : known) : bool = match known with Declared Text | Plain Text -> true | _ -> false in
  let is_concatenated : bool = operator = Add && (is_text left_known || is_text right_known) in
  let coercion : Coercions.conversion option =
    match operator with
    | Less | Less_or_equal | Greater | Greater_or_equal -> Some Compared
    | _ when is_concatenated -> Some Concatenated
    | Add | Subtract | Multiply | Divide | Remainder | Power -> Some Arithmetic
    | _ -> None
  in
  (match coercion with
   | Some site -> Typing_arguments.texts_coerced state ~site ~operands:[ ((fun () -> operand_text left), left_known); ((fun () -> operand_text right), right_known) ] ~at
   | None -> ());
  let missed_answer : string option =
    match (operand_code left, operand_code right) with
    | Some left_code, Some right_code when State.is_typed_code state -> Typeof_answers.missed ~operator left_code right_code
    | _ -> None
  in
  let tag_read operand = match operand_code operand with Some (Member { key = "tag"; position; _ }) -> Hashtbl.find_opt state.tag_reads position.offset | _ -> None in
  let union_compare : string option =
    match (operator, left_known, right_known) with
    | (Strict_equal | Strict_not_equal | Less | Less_or_equal | Greater | Greater_or_equal), Declared (Union _), Declared (Union _) ->
      Some (Typing_texts.union_compared_refusal ~text:(text ()))
    | (Less | Less_or_equal | Greater | Greater_or_equal), _, _ when tag_read left <> None || tag_read right <> None ->
      Some (Typing_texts.union_tag_ordered_refusal ~text:(text ()) ~operator)
    | (Strict_equal | Strict_not_equal), _, _ -> (
      let written operand = match operand_code operand with Some (Text tag) -> Some tag | _ -> None in
      let pair =
        match (tag_read left, written right, tag_read right, written left) with
        | Some union, Some tag, _, _ -> Some (union, tag)
        | _, _, Some union, Some tag -> Some (union, tag)
        | _ -> None
      in
      match pair with
      | Some (union, tag) when Kava_types.tagged_variant union tag = None -> Some (Typing_texts.union_tag_never_refusal ~text:(text ()) ~operator ~tag union)
      | _ -> None)
    | _ -> None
  in
  match (missed_answer, union_compare) with
  | _, Some why ->
    State.refused state (place ()) why;
    unknown (Named (text ())) Refused
  | Some missed, None ->
    State.refused state (place ()) (Typing_texts.typeof_answer_refusal ~text:(text ()) ~operator ~missed);
    unknown (Named (text ())) Refused
  | None, None ->
  if is_concatenated then (match (left_known, right_known) with Declared _, _ | _, Declared _ -> Declared Text | _ -> Plain Text)
  else
    let decimal_whole operand =
      match operand_code operand with
      | Some (Number (value, Decimal, _)) when Float.trunc value = value -> Some value
      | Some (Unary { operator = Negate; operand = Number (value, Decimal, _); _ }) when Float.trunc value = value -> Some (-.value)
      | _ -> None
    in
    let integer_shape (known : known) = match known with Declared shape when Typing_shapes.is_integer shape -> Some shape | _ -> None in
    let misspelled =
      match ((integer_shape left_known, decimal_whole right), (integer_shape right_known, decimal_whole left)) with
      | (Some shape, Some value), _ | _, (Some shape, Some value) -> Some (shape, value)
      | _ -> None
    in
    match misspelled with
    | Some (shape, value) ->
      State.refused state (place ()) (Typing_texts.misspelled_operand_refusal ~text:(text ()) shape value);
      unknown (Named (text ())) Refused
    | None -> (
      let shaped (known : known) = match known with Declared shape -> `Shaped (shape, true) | Plain shape -> `Shaped (shape, false) | Literal -> `Literally | _ -> `Shapeless in
      let left_shape = shaped left_known and right_shape = shaped right_known in
      (* The operands' one type, each literal side given it (settled where
         the Roc's second walk types it: after both operands' walks). *)
      let operands =
        match (left_shape, right_shape) with
        | `Shaped (one, one_declared), `Shaped (other, other_declared) -> (
          match Typing_shapes.meeting_type one other with
          | Some met -> `Settled (met, one_declared || other_declared)
          | None when Kava_types.equal one other -> `Settled (one, one_declared || other_declared)
          | None when one_declared || other_declared -> `Mixed (one, other)
          | None -> `Loose)
        | `Shaped (one, declared), `Literally ->
          if Typing_shapes.is_numeric one then begin
            operand_settled state ~at right one;
            `Settled (one, declared)
          end
          else if declared then `Mixed (one, Kava_types.Number)
          else `Loose
        | `Literally, `Shaped (other, declared) ->
          if Typing_shapes.is_numeric other then begin
            operand_settled state ~at left other;
            `Settled (other, declared)
          end
          else if declared then `Mixed (Kava_types.Number, other)
          else `Loose
        | `Literally, `Literally -> (
          match numeric_want want with
          | Some shape when not compares ->
            operand_settled state ~at left shape;
            operand_settled state ~at right shape;
            `Settled (shape, true)
          | _ -> `Literals)
        | _ -> `Loose
      in
      if operator = Power then begin
        let is_power_type (shape : Kava_types.shape) : bool = match shape with Whole _ -> true | _ -> false in
        let allowed =
          match (left_shape, right_shape, operands) with
          | `Shaped (one, true), `Shaped (other, true), `Settled (shape, _) when one = other && is_power_type one -> Some shape
          | `Shaped (one, true), `Literally, `Settled (shape, _) when is_power_type one -> Some shape
          | `Literally, `Shaped (other, true), `Settled (shape, _) when is_power_type other -> Some shape
          | `Literally, `Literally, `Settled (shape, _) when is_power_type shape -> Some shape
          | _ -> None
        in
        let refuse why =
          State.refused state (place ()) why;
          unknown (Named (text ())) Refused
        in
        match (allowed, trap) with
        | Some (Whole integer_type as shape), `Operator ->
          State.add_trap state ~at ~span:(edits_span span) ~operator:at ~operation:(Integer_trap (Powered, integer_type));
          Declared shape
        | Some shape, `Untrapped -> Declared shape
        | Some _, _ -> refuse Typing_texts.power_assignment_refusal
        | None, _ -> (
          let written = match Hashtbl.find_opt state.power_literals at.offset with Some texts -> texts | None -> ("", "") in
          let quoted operand source = match operand_code operand with Some (Number _) when source <> "" -> source | _ -> operand_text operand in
          let power_text = quoted left (fst written) ^ " ** " ^ quoted right (snd written) in
          let safe = Kava_integers.safe_integer_range in
          let is_past operand : bool = match operand_code operand with Some (Number (value, _, _)) -> value > safe.high || value < safe.low | _ -> false in
          let out_of_range =
            match (left_shape, right_shape) with
            | `Shaped (Whole integer_type, true), _ when is_past right -> Some (integer_type, quoted right (snd written))
            | _, `Shaped (Whole integer_type, true) when is_past left -> Some (integer_type, quoted left (fst written))
            | _ -> None
          in
          match out_of_range with
          | Some (integer_type, literal) -> refuse (Typing_texts.power_range_refusal ~literal integer_type)
          | None -> refuse (Typing_texts.power_refusal power_text))
      end
      else
        match operands with
        | `Literals -> if compares then Plain Boolean else if operator = Divide then Plain Number else Literal
        | `Loose -> (
          if compares then Plain Boolean
          else match (left_known, right_known) with Unknown _, _ -> left_known | _, Unknown _ -> right_known | _ -> unknown (Named (text ())) Loose_arithmetic)
        | `Mixed (one, other) ->
          let narrow =
            if one = Kava_types.Boolean then left
            else if other = Kava_types.Boolean then right
            else if one = Kava_types.Text then right
            else if other = Kava_types.Text then left
            else if one = Kava_types.Whole I32 || (one = Whole I64 && other = Number) then left
            else right
          in
          State.refused state (place ()) (Typing_texts.mixed_refusal ~text:(text ()) ~operator ~narrow:(operand_text narrow) one other);
          unknown (Named (text ())) Mixes_types
        | `Settled (shape, loosely_declared) ->
          let is_declared : bool = loosely_declared || want = Want shape in
          settled state ~operator ~left ~right ~at ~span ~shape ~is_declared ~trap)

(* The result of an operation whose operands met in [shape]. *)
and settled (state : State.t) ~operator ~left ~right ~at ~span ~shape ~is_declared ~trap : known =
  let text () = operand_text left ^ " " ^ Expression_text.operator_spelling operator ^ " " ^ operand_text right in
  let place () = operand_place left at in
  let made result = if is_declared then Declared result else Plain result in
  if is_comparison operator then made Boolean
  else if is_bitwise operator then
    if shape = Whole I32 then if operator = Shift_right_unsigned then made (Whole I64) else made (Whole I32)
    else if is_declared && Typing_shapes.is_numeric shape then begin
      State.refused state (place ()) (Typing_texts.bitwise_refusal ~text:(text ()) shape);
      unknown (Named (text ())) Refused
    end
    else unknown (Named (text ())) Own_bitwise
  else if not (Typing_shapes.is_numeric shape) then
    if is_declared then begin
      State.refused state (place ()) (Typing_texts.scalar_operands_refusal ~text:(text ()) ~operator shape);
      unknown (Named (text ())) Refused
    end
    else unknown (Named (text ())) Own_arithmetic
  else if shape = Whole I32 && operator = Divide then made Number
  else if Typing_shapes.is_integer shape && is_declared && operator = Divide then begin
    State.refused state (place ()) (Typing_texts.integer_division_refusal ~text:(text ()) ~left:(operand_text left) ~right:(operand_text right) shape);
    Declared Number
  end
  else if Typing_shapes.is_integer shape && not is_declared then
    let receiver operand = Option.bind (operand_code operand) method_receiver in
    let root = match receiver left with Some name -> Some name | None -> receiver right in
    unknown (Named (text ())) (Builtin_arithmetic root)
  else
    match shape with
    | Whole integer_type ->
      let kind : Trap.integer_operation = if operator = Remainder then Remainder else Overflow in
      (match trap with
       | `Operator -> State.add_trap state ~at ~span:(edits_span span) ~operator:at ~operation:(Integer_trap (kind, integer_type))
       | `Compound (combined, assigned_at, operator_at, assigned_span) -> (
         (* Only `+=`, `-=`, `*=` and `%=` reach an integer's trap: a bitwise
            operator's answer is made above, and `/=` and `**=` refused. *)
         match Trap.compound_assignment combined with
         | Some compound -> State.add_trap state ~at:assigned_at ~span:assigned_span ~operator:operator_at ~operation:(Integer_trap (Compound compound, integer_type))
         | None -> invalid_arg "Typing_walk.settled: a compound operator with no trap")
       | `Step (step, fixity, stepped_at, operator_at, stepped_span) ->
         State.add_trap state ~at:stepped_at ~span:stepped_span ~operator:operator_at ~operation:(Integer_trap (Stepped (step, fixity), integer_type))
       | `Untrapped -> ());
      Declared shape
    | _ -> made shape

and assignment_type (state : State.t) ~(target : Ast.target) ~(operator : Ast.assignment_operator) ~value ~at ~operator_at ~span =
  State.move_here state at;
  match target with
  | To_name (local, (Local { binding = variable; _ } as slot), name_at) -> (
    (* The value is typed first, under the name's fact (JavaScript reads it
       before it assigns), then the fact dies. *)
    let assigned = (
    let binding = State.variable_binding state variable in
    let combined = match operator with Combine combined -> Some combined | Logically _ | Set -> None in
    let read = name_operand state ~local ~slot ~name_at in
    let written_text =
      match combined with
      | Some combined -> local ^ " " ^ Typing_texts.compound_text combined ^ " " ^ spelling value
      | None -> local ^ " = " ^ spelling value
    in
    let untyped_value () =
      match combined with
      | Some combined -> binary state ~operator:combined ~left:read ~right:(Code value) ~at ~span ~want:Free ~trap:(`Compound (combined, at, operator_at, edits_span span))
      | None -> free state value
    in
    let kept_value () =
      let known = untyped_value () in
      Typing_locals.kept_in_local state ~variable ~local ~known ~at;
      known
    in
    match binding with
    | Callable callee when State.has_typed_parameter callee ->
      ignore (free state value);
      State.refused state at (Typing_texts.typed_function_assigned_refusal local);
      unknown (Named local) Is_function
    | _ -> (
      match State.write_rule binding with
      | `Held shape -> (
        match combined with
        | Some combined ->
          let compound_written = local ^ " " ^ Expression_text.operator_spelling combined ^ " " ^ spelling value in
          let known = binary state ~operator:combined ~left:read ~right:(Code value) ~at ~span ~want:(Want shape) ~trap:(`Compound (combined, at, operator_at, edits_span span)) in
          Typing_locals.local_held state ~local ~variable ~shape ~known ~text:written_text ~written_as:(Writes compound_written) ~is_division:(combined = Divide) ~at;
          known
        | None ->
          let known = expression state value (Want shape) in
          Typing_locals.local_held state ~local ~variable ~shape ~known ~text:(spelling value) ~written_as:Itself ~is_division:(is_quotient value) ~at:(start_place value at);
          Declared shape)
      | `Inferred shape ->
        let known = kept_value () in
        Typing_locals.inferred_written state ~local ~variable ~shape ~known ~text:written_text ~at;
        known
      | `Starts_as_literal -> Typing_locals.literal_written state ~variable ~local ~text:written_text ~at kept_value
      | `Free -> kept_value ()
      | `Unwritable -> free state value)) in
    state.narrowed <- Typing_narrowing.killed state.narrowed variable;
    assigned)
  | To_name _ -> free state value
  | To_member (receiver, key) -> member_written state ~receiver ~key ~change:(`Assigned (operator, value)) ~at ~operator_at ~span
  | To_index { receiver; key; position = bracket_at; span = target_span } -> item_written state ~receiver ~key ~bracket_at ~target_span ~change:(`Assigned (operator, value)) ~at

and update (state : State.t) ~(target : Ast.target) ~step ~fixity ~at ~operator_at ~span =
  State.move_here state at;
  match target with
  | To_name (local, (Local { binding = variable; _ } as slot), name_at) -> (
    state.narrowed <- Typing_narrowing.killed state.narrowed variable;
    let operator : Ast.binary_operator = match step with Increment -> Add | Decrement -> Subtract in
    let read = name_operand state ~local ~slot ~name_at in
    let stepped want = binary state ~operator ~left:read ~right:Step_one ~at ~span ~want ~trap:(`Step (step, fixity, at, operator_at, edits_span span)) in
    let stepped_text = Typing_texts.stepped_text step fixity (Expression_text.target_spelling target) in
    match State.write_rule (State.variable_binding state variable) with
    | `Held shape | `Inferred shape ->
      if Typing_shapes.is_numeric shape then ignore (stepped (Want shape)) else State.refused state at (Typing_texts.step_refusal ~text:stepped_text ~local shape);
      Declared shape
    | `Starts_as_literal -> Typing_locals.literal_written state ~variable ~local ~text:stepped_text ~at (fun () -> stepped Free)
    | `Free -> stepped Free
    | `Unwritable -> unknown (Named local) Typeless)
  | To_name (local, _, _) -> unknown (Named local) Declared_nowhere
  | To_member (receiver, key) -> member_written state ~receiver ~key ~change:(`Step (step, fixity)) ~at ~operator_at ~span
  | To_index { receiver; key; position = bracket_at; span = target_span } -> item_written state ~receiver ~key ~bracket_at ~target_span ~change:(`Step (step, fixity)) ~at

(* A walk's end: where it left [here], if it moved it. *)
and walked_end (state : State.t) walk =
  let moves = state.here_moves in
  let known = walk () in
  (known, if state.here_moves > moves then Some state.here else None)

(* An instance made of no class or type kava proves: the callee and the
   arguments walked, the instance unproved. *)
(* `new Map(...)` or `new Set(...)` as [want] has it: the one home of what a
   made collection is, whether its type is written on it or wanted by its
   place. *)
and collection_made (state : State.t) (code : Ast.expression) (want : want) : known =
  match code with
  | New (Name (("Map" | "Set") as made, Global _, _), [], _) -> (
    match want with
    | Want (Map_of (key, value)) when made = "Map" -> Declared (Map_of (key, value))
    | Want (Set_of item) when made = "Set" -> Declared (Set_of item)
    | _ -> unknown (Written code) (Made_untyped (if made = "Map" then Made_map else Made_set)))
  | New ((Name ("Map", Global _, _) as callee), ([ Single source ] as arguments), _) -> (
    match (want, source) with
    (* A typed Map's source is its pairs written in place: each key held as
       the Map's key (a key place), each value as its value. *)
    | Want (Map_of (key, value)), Array_lit (pairs, _) ->
      pairs_held state ~pairs ~key ~value;
      Declared (Map_of (key, value))
    | Want (Map_of _ as map), _ ->
      let at = start_place source state.here in
      ignore (free state source);
      State.refused state at (Typing_texts.map_source_refusal ~text:(spelling source) map);
      Declared map
    | _ -> untyped_new state ~code ~callee ~arguments)
  | New (Name ("Set", Global _, _), [ Single source ], _) -> (
    match want with
    | Want (Set_of item) -> (
      match source with
      (* An array literal's items are the Set's items, each held as one (a key
         place), not as an array's item. *)
      | Array_lit (items, _) ->
        items_held state ~items ~item ~place:("the " ^ Typing_shapes.written_name (Set_of item) ^ "'s item") ~is_key_place:true;
        Declared (Set_of item)
      | _ ->
        (* Any other source is typed by its own declared type: an array or
           a Set of the item, or a typed Map's keys() or values() written in
           place (iterator_items). *)
        let at = start_place source state.here in
        let source_known =
          match source with
          | Call { callee = Member { receiver; key = ("entries" | "keys" | "values") as part; _ }; arguments = []; position; span } ->
            iterator_items state ~iterable:source ~receiver ~part ~position ~span
          | New (Name ("Set", Global _, _), _, _) -> expression state source (Want (Set_of item))
          | _ -> expression state source (Want (Array_of item))
        in
        let refuse found = State.refused state at (Typing_texts.set_source_refusal ~text:(spelling source) ~item ~found) in
        (match source_known with
         | Declared (Array_of found | Set_of found) when found = item -> ()
         | Declared (Array_of found | Set_of found) -> refuse (Some found)
         | _ -> refuse None);
        Declared (Set_of item))
    | _ ->
      ignore (free state source);
      unknown (Written code) Unproved_instance)
  | New (callee, arguments, _) -> untyped_new state ~code ~callee ~arguments
  | _ -> invalid_arg "Typing_walk.collection_made: not a `new`"

(* `new Array(n).fill(v)`: a `T[]` of n items, each v. T is the `new`'s
   type argument, `new Array<T>(n)`, or else the place's want; with
   neither, an array made with no item type. n is a whole number, and a
   trap at `Array` stops a length no array has (outside 0 to 2^32 - 1),
   where JavaScript throws its RangeError. The array is kept at the call
   for the backends. *)
and array_filled (state : State.t) ~code ~(name_at : Lexer.source_position) ~length ~value ~(position : Lexer.source_position) ~span ~want : known =
  let item =
    match (Hashtbl.find_opt state.typed_makes name_at.offset, want) with
    | Some (Array_of item), _ | None, Want (Array_of item) -> Some item
    | _ -> None
  in
  let length_at = start_place length state.here in
  let is_whole_literal : bool = match length with Number (value, _, _) -> Float.is_integer value | _ -> false in
  (match expression state length (Want (Whole I64)) with
   | (Declared found | Plain found) when Typing_shapes.is_integer found -> ()
   | Literal when is_whole_literal -> ()
   | Declared found | Plain found -> State.refused state length_at (Typing_texts.array_length_refusal ~text:(spelling length) (Typing_shapes.written_name found))
   | _ -> State.refused state length_at (Typing_texts.array_length_refusal ~text:(spelling length) "of no known type"));
  match item with
  | Some item ->
    State.add_trap state ~at:name_at ~span:(edits_span span) ~operator:name_at ~operation:Made_length;
    place_held ~is_key_place:false state ~code:value ~place:("the " ^ Typing_shapes.written_name (Array_of item) ^ "'s item") ~shape:item;
    let known = Declared (Array_of item) in
    site_kept state Call position known;
    known
  | None ->
    ignore (free state value);
    unknown (Written code) (Made_untyped Made_array)

and untyped_new (state : State.t) ~code ~callee ~arguments =
  ignore (free state callee);
  elements_walked state arguments;
  unknown (Written code) Unproved_instance

(* The items an iterator call written in place gives, `x.keys()`,
   `x.values()` or `x.entries()`: a typed Map's keys or values as an array
   of them, its entries as the Map itself; any other receiver's call read
   as the call it is, a Set's or a string's as an array of its items. The
   receiver is walked once. The one home of what a Map's iterator holds,
   for a loop's head and a Set's source. *)
and iterator_items (state : State.t) ~(iterable : Ast.expression) ~receiver ~part ~position ~span : known =
  let object_known, object_end = walked_end state (fun () -> free state receiver) in
  match (object_known, part) with
  | Declared (Map_of _), "entries" -> object_known
  | Declared (Map_of (key, _)), "keys" -> Declared (Array_of key)
  | Declared (Map_of (_, value)), _ -> Declared (Array_of value)
  | _ -> (
    State.move_here state position;
    here_replayed state object_end;
    let known = method_call ~receiver_known:object_known state ~code:iterable ~receiver ~method_name:part ~arguments:[] ~at:position ~span:(edits_span span) in
    site_kept state Call position known;
    match known with Declared (Set_of item) -> Declared (Array_of item) | Declared Text | Plain Text -> Declared (Array_of Text) | found -> found)

(* A property written: a typed record's or instance's field held to its
   type; a property of a value of no known type takes no typed value. The
   object is walked once, and a compound write's or a step's read of the
   field is its implied read, kept at the write's own place (C1). *)
and member_written (state : State.t) ~receiver ~key ~change ~at ~operator_at ~span =
  let object_known, object_end = walked_end state (fun () -> free state receiver) in
  let written = spelling receiver ^ "." ^ key in
  let read = { place = start_place receiver at; walk_end = object_end } in
  let refuse why =
    State.refused state at why;
    unknown (Named written) Refused
  in
  let field =
    match object_known with
    | Declared (Record fields) -> ( match List.assoc_opt key fields with Some field -> `Field field | None -> `Lacking (Typing_texts.field_missing_refusal ~object_text:(spelling receiver) (Record fields) key))
    | Declared (Instance class_name) -> (
      match Class_table.field_type state.classes ~class_name key with
      | Some field -> `Field field
      | None -> `Lacking (Typing_texts.field_undeclared_refusal ~text:written ~key class_name))
    | Declared (Union union) -> `Lacking (Typing_texts.union_written_refusal ~written union)
    | _ -> `Untyped
  in
  match field with
  | `Field field -> typed_change state ~read ~written ~field ~change ~at ~operator_at ~span
  | `Lacking why -> refuse why
  | `Untyped when Class_table.has_typed_member state.classes key -> refuse (Typing_texts.typed_member_write_refusal ~written ~object_text:(spelling receiver) key)
  | `Untyped -> (
    match (object_known, change) with
    | Declared (Array_of item), _ -> refuse (Typing_texts.array_property_refusal ~key (Array_of item))
    | _, `Assigned (_, value) ->
      let known = free state value in
      Typing_locals.kept_typed state ~known ~text:(fun () -> spelling value) ~place:(Property_target (To_member (receiver, key))) ~at:(fun () -> at);
      unknown (Named written) Property_written
    | _, `Step _ -> unknown (Named written) Property_written)

(* A typed field changed: assigned (held to its type), combined or stepped
   (its arithmetic and trap a typed name's). *)
and typed_change (state : State.t) ~(read : field_read) ~written ~field ~change ~at ~operator_at ~span =
  let field_operand = Walked { text = lazy written; place = read.place; read = (fun _ -> Declared field); walk_end = read.walk_end } in
  let place = "`" ^ written ^ "`" in
  let implied_read () = site_kept state Member_read at (Declared field) in
  match change with
  | `Assigned (Ast.Combine combined, value) -> (
    implied_read ();
    let known =
      binary state ~operator:combined ~left:field_operand ~right:(Code value) ~at ~span ~want:(Want field) ~trap:(`Compound (combined, at, operator_at, edits_span span))
    in
    let text = written ^ " " ^ Typing_texts.compound_text combined ^ " " ^ spelling value in
    match Typing_texts.fit_refusal known { text; is_division = is_quotient value; place; shape = field; is_key_place = false } with Some why -> State.refused state at why; known | None -> known)
  | `Assigned (_, value) ->
    place_held ~is_key_place:false state ~code:value ~place ~shape:field;
    Declared field
  | `Step (step, fixity) ->
    if Typing_shapes.is_numeric field then begin
      implied_read ();
      let operator : Ast.binary_operator = match step with Increment -> Add | Decrement -> Subtract in
      ignore
        (binary state ~operator ~left:field_operand ~right:Step_one ~at ~span ~want:(Want field)
           ~trap:(`Step (step, fixity, at, operator_at, edits_span span)))
    end
    else State.refused state at (Typing_texts.stepped_field_refusal ~written field);
    Declared field

(* An item written: a typed array's held to its item type, a store trap
   where it lands; a step or a combining write reads the item first, which
   may be `undefined`. *)
and item_written (state : State.t) ~receiver ~key ~bracket_at ~target_span ~change ~at =
  let object_known = free state receiver in
  let key_known = free state key in
  Typing_arguments.operands_coerced state ~site:Key ~operands:[ (key, key_known) ] ~at;
  let written = spelling receiver ^ "[" ^ spelling key ^ "]" in
  match (object_known, change) with
  | Declared (Array_of item), `Assigned (Ast.Set, value) ->
    let is_index : bool = match key_known with Declared found | Plain found -> Typing_shapes.is_integer found | Literal -> true | _ -> false in
    place_held ~is_key_place:false state ~code:value ~place:("the " ^ Typing_shapes.written_name (Array_of item) ^ "'s item") ~shape:item;
    if is_index then State.add_trap state ~at ~span:(edits_span target_span) ~operator:bracket_at ~operation:(Item_trap Stored)
    else State.refused state at (Typing_texts.store_index_refusal ~written ~key:(spelling key));
    Declared item
  | Declared (Array_of item), _ ->
    State.refused state at (Typing_texts.item_changed_refusal ~written (Array_of item));
    unknown (Named written) Refused
  | _, `Assigned (_, value) ->
    let known = free state value in
    Typing_locals.kept_typed state ~known ~text:(fun () -> spelling value) ~place:(Item_target (To_index { receiver; key; position = bracket_at; span = target_span })) ~at:(fun () -> at);
    unknown (Named written) Item_written
  | _ -> unknown (Named written) Item_written

and builtin_read ?(skip = 0) (state : State.t) ~(builtin : Builtin_table.builtin) ~(arguments : Ast.element list) ~at ~receiver =
  let count = List.length arguments in
  let held = if not (State.is_held_code state) then `Unheld else match Coercions.parameters builtin count with Ok parameters -> `Listed parameters | Error why -> `Unlisted why in
  let has_spread : bool = List.exists (fun (argument : Ast.element) -> match argument with Spread _ -> true | Single _ -> false) arguments in
  (* The canvas host's rows hold typed code alone. *)
  let is_arity_held : bool = skip = 0 && (State.is_held_code state || not (Builtin_table.is_canvas_host builtin)) in
  if is_arity_held then (match Coercions.arity_fault builtin { argument_count = count; has_spread; receiver } with Ok () -> () | Error why -> State.said_refused state at why);
  let given =
    Long_lists.mapi
      (fun place_index (argument : Ast.element) ->
        let index = place_index + skip in
        let value, place = match argument with Single code -> (code, start_place code at) | Spread (code, spread_at) -> (code, spread_at) in
        let known = free state value in
        let seen = match argument with Single _ -> known | Spread _ -> unknown Unnamed Spread in
        (match held with
         | `Listed parameters ->
           let parameter = match List.nth_opt parameters index with Some parameter -> parameter | None -> Builtin_table.Passed in
           Typing_arguments.operands_coerced state ~site:(Argument parameter) ~operands:[ (value, seen) ] ~at:place
         | _ -> ());
        seen)
      (List.filteri (fun index _ -> index >= skip) arguments)
  in
  (match held with `Unlisted why -> State.coercion_refused state at why | _ -> ());
  given

and call_type (state : State.t) ~code ~callee ~(arguments : Ast.element list) ~at ~span =
  State.move_here state at;
  match callee with
  | Name (class_name, _, name_at) when State.is_typed_class state class_name ->
    let signature = State.constructor_types state class_name in
    ignore (direct_call state ~function_name:class_name ~signature ~arguments ~at:name_at);
    Declared (Instance class_name)
  | Name (name, _, name_at) when String.starts_with ~prefix:"#construct " name ->
    let parent = String.sub name 11 (String.length name - 11) in
    let given = match arguments with _ :: rest -> rest | [] -> [] in
    if State.is_typed_class state parent then ignore (direct_call state ~function_name:parent ~signature:(State.constructor_types state parent) ~arguments:given ~at:name_at)
    else elements_walked state given;
    unknown Unnamed Constructor_call
  | Name (local, Local { binding = variable; _ }, name_at) -> (
    match State.variable_binding state variable with
    | Callable signature ->
      arity_held state ~function_name:local ~variable ~arguments ~at:name_at;
      let known = direct_call state ~function_name:local ~signature ~arguments ~at:name_at in
      if Hashtbl.mem state.closure_makers variable then unknown (Written code) (Closure_made local)
      else if signature.result = Untyped_result && is_valueless state variable then unknown Unnamed (Call_void { callee = local; is_said = false })
      else known
    | binding ->
      let place, why =
        match binding with
        | Local (Unknown { why = Closure_made maker; _ }) -> (Function_value local, Closure_used { holder = Named local; maker })
        | Parameter -> (Function_value local, Parameter_called local)
        | _ -> (Untyped_code local, Named_untyped local)
      in
      ignore (free state callee);
      untyped_reached state ~values:arguments ~place;
      unknown (Written code) why)
  | Name (name, slot, name_at) ->
    if List.mem name Typing_shapes.reserved_names then conversion_type state ~code ~conversion:name ~arguments ~at:name_at ~span
    else begin
      (match slot with
       | Global _ | Undeclared -> ignore (builtin_read state ~builtin:(Of_global name) ~arguments ~at ~receiver:Unspelled)
       | _ -> untyped_reached state ~values:arguments ~place:(Untyped_code name));
      match (Global_conversions.called code, slot) with
      | Some (String_of _), _ -> made_text state
      | Some (Number_of _), _ -> Plain Number
      | None, (Global _ | Undeclared) -> (
        match Builtin_table.answer (Of_global name) with Some shape -> Plain shape | None -> unknown (Written code) (Unanswered name))
      | None, _ -> unknown (Written code) (Unanswered name)
    end
  | Member { receiver = Name ("Math", Global _, _); key = method_name; position = dot_at; _ } -> math_call state ~code ~method_name ~arguments ~at ~dot_at ~span
  | Member { receiver = Name ("Array", Global _, _); key = "isArray"; _ } ->
    elements_walked state arguments;
    Plain Boolean
  | Member { receiver = Name (("console" | "JSON" | "String" | "Number"), Global _, _); _ } ->
    elements_walked state arguments;
    unknown (Written code) Builtin_answer
  | Member { receiver; key = method_name; _ } -> method_call state ~code ~receiver ~method_name ~arguments ~at ~span
  | _ ->
    ignore (free state callee);
    untyped_reached state ~values:arguments ~place:Untyped_destination;
    unknown (Written code) Untyped_callee

and method_call ?receiver_known (state : State.t) ~code ~receiver ~method_name ~arguments ~at ~span =
  let known = match receiver_known with Some known -> known | None -> free state receiver in
  let spelled () = Coercions.receiver_spelled receiver in
  (match known with
   | (Declared Text | Plain Text) when method_name = "localeCompare" -> State.refused state at Coercions.locale_compare_why
   | Declared Text | Plain Text -> ignore (builtin_read state ~builtin:(Of_text method_name) ~arguments ~at ~receiver:(spelled ()))
   | Plain (Array_of item) ->
     untyped_reached state ~values:arguments ~place:(Untyped_method method_name);
     let has_spread : bool = List.exists (fun (argument : Ast.element) -> match argument with Spread _ -> true | Single _ -> false) arguments in
     (match Coercions.arity_fault (Of_array method_name) { argument_count = List.length arguments; has_spread; receiver = spelled () } with
      | Ok () -> ()
      | Error why -> State.said_refused state at why);
     if method_name = "join" && State.is_held_code state then (
       match Coercions.check_operands Joined [ { evidence = Shaped item; text = (fun () -> spelling code) } ] with Ok () -> () | Error why -> State.coercion_refused state at why)
   | Declared (Array_of _) -> ()
   | Declared (Map_of _) | Declared (Set_of _) -> ()
   | Declared (Instance _) -> ()
   | _ when Class_table.has_typed_member state.classes method_name ->
     untyped_reached state ~values:arguments ~place:(Untyped_method method_name);
     State.refused state at (Typing_texts.typed_member_reach_refusal ~text:(spelling code) ~object_text:(spelling receiver) method_name)
   | _ ->
     let place =
       match receiver with
       | Name (receiver_name, Local { binding; _ }, _) -> ( match State.variable_binding state binding with Local _ -> Local_method (method_name, receiver_name) | _ -> Untyped_method method_name)
       | _ -> Untyped_method method_name
     in
     untyped_reached state ~values:arguments ~place;
     (match known with
      | Unknown _ when not (Bindings_facts.Names.mem method_name state.written_methods) -> (
        let has_spread : bool = List.exists (fun (argument : Ast.element) -> match argument with Spread _ -> true | Single _ -> false) arguments in
        match Coercions.method_arity_fault method_name { argument_count = List.length arguments; has_spread; receiver = spelled () } with
        | Ok () -> ()
        | Error why -> State.said_refused state at why)
      | _ -> ());
     if method_name = "join" then Typing_arguments.operands_coerced state ~site:Joined ~operands:[ (receiver, known) ] ~at);
  match known with
  | Declared (Array_of item) -> array_method state ~code ~item ~method_name ~arguments ~at ~receiver:(spelled ())
  | Declared (Map_of (key, value)) -> map_method state ~code ~key ~value ~method_name ~arguments ~at ~span
  | Declared (Set_of item) -> set_method state ~code ~item ~method_name ~arguments ~at
  | Declared (Instance class_name) -> instance_member state ~receiver ~class_name ~key:method_name ~called:(Some arguments) ~text:(fun () -> spelling code)
  | _ -> (
    let answer =
      match known with
      | Declared Text | Plain Text -> Typing_shapes.text_method_answer method_name
      | Plain (Array_of item) -> (
        (* An agreed array literal's: its `[` keeps the array's shape, as a
           typed place's does (array_type), so a backend lowers it. *)
        match (receiver, literal_array_answer method_name) with
        | Array_lit (_, bracket_at), (Some _ as answer) ->
          site_kept state Array_literal bracket_at (Plain (Array_of item));
          answer
        | _ -> if method_name = "toString" then Some Kava_types.Text else None)
      | (Declared _ | Plain _) when method_name = "toString" -> Some Kava_types.Text
      | _ -> None
    in
    match (answer, known) with
    | Some shape, Declared _ -> Declared shape
    | Some (Array_of item), _ -> Declared (Array_of item)
    | Some shape, _ -> Plain shape
    | None, Unknown { why = Closure_made maker; _ } -> unknown (Written code) (Closure_used { holder = Written receiver; maker })
    | None, Unknown { subject; why = Untyped_object_literal } -> unknown subject Untyped_object_literal
    | None, Unknown _ when Typing_shapes.text_method_answer method_name <> None -> unknown (Written code) (Unknown_receiver receiver)
    | _ -> unknown (Written code) (Unlisted_method method_name))

(* A call of `Math`'s: of numbers, a `number`; `min`, `max`, `abs` and the
   roundings of integers keep their type, the operands met as an
   operator's are, each literal settled to it; an i32's `abs` traps.
   `imul` takes i32s and gives an i32, its literals settled to i32; a
   declared operand of another numeric type is refused as a bitwise
   operator's is, since JavaScript would cut its bits to 32. *)
and math_call (state : State.t) ~code ~method_name ~(arguments : Ast.element list) ~at ~dot_at ~span =
  let has_spread : bool = List.exists (fun (argument : Ast.element) -> match argument with Spread _ -> true | Single _ -> false) arguments in
  (match Coercions.arity_fault (Of_math method_name) { argument_count = List.length arguments; has_spread; receiver = Unspelled } with
   | Ok () -> ()
   | Error why -> State.said_refused state at why);
  let met = ref None and declared_seen = ref false and literals = ref [] and why = ref None in
  List.iter
    (fun (argument : Ast.element) ->
      match argument with
      | Single value -> (
        let known = free state value in
        Typing_arguments.operands_coerced state ~site:(Argument Number) ~operands:[ (value, known) ] ~at:(start_place value at);
        let shape =
          match known with
          | Declared found ->
            declared_seen := true;
            Some found
          | Plain found -> Some found
          | Literal ->
            literals := value :: !literals;
            None
          | _ ->
            why := Some Math_on_non_number;
            None
        in
        match (shape, !met) with
        | Some found, None when Typing_shapes.is_numeric found -> met := Some found
        | Some found, Some before -> ( match Typing_shapes.meeting_type before found with Some wider -> met := Some wider | None -> why := Some Math_mixed_i64)
        | Some _, None -> why := Some Math_on_non_number
        | None, _ -> ())
      | Spread (value, _) ->
        ignore (free state value);
        why := Some Math_on_spread)
    arguments;
  let made shape = if !declared_seen then Declared shape else Plain shape in
  let keeps : bool = List.mem method_name [ "min"; "max"; "abs"; "floor"; "ceil"; "round"; "trunc" ] in
  match (!why, !met) with
  | Some why, _ -> unknown (Written code) why
  | None, (None | Some (Whole I32)) when method_name = "imul" ->
    List.iter (fun literal -> ignore (settle state literal (Whole I32))) (List.rev !literals);
    made (Whole I32)
  | None, Some shape when method_name = "imul" ->
    if !declared_seen then begin
      State.refused state at (Typing_texts.bitwise_refusal ~text:(spelling code) shape);
      Declared (Whole I32)
    end
    else unknown (Written code) Own_bitwise
  | None, Some (Whole integer_type as shape) when keeps ->
    List.iter (fun literal -> ignore (settle state literal shape)) (List.rev !literals);
    (* Placed at the token before the `.`, as the Roc's checked builds place
       it: `Math`, or the `)` of `(Math).abs`. *)
    if method_name = "abs" && integer_type = I32 then State.add_trap state ~at ~span ~operator:(State.token_before state dot_at) ~operation:(Integer_trap (Absolute, I32));
    made shape
  | None, Some (Whole I64) -> unknown (Written code) (Math_on_i64 method_name)
  | None, _ ->
    (* Number-valued: its literal arguments settled to number, as the
       integer branch above settles them to its type. *)
    List.iter (fun literal -> ignore (settle state literal Number)) (List.rev !literals);
    made Number

(* Each argument held to one type; [is_key_place] for a Map's key or a
   Set's item. *)
and each_held ~is_key_place (state : State.t) ~(arguments : Ast.element list) ~shape ~place =
  List.iter
    (fun (argument : Ast.element) ->
      match argument with
      | Single value -> place_held ~is_key_place state ~code:value ~place ~shape
      | Spread (value, _) ->
        let at = start_place value state.here in
        ignore (free state value);
        State.refused state at (Typing_texts.spread_place_refusal shape))
    arguments

(* A Map's or a Set's method the rules don't know: its arguments read. *)
and unknown_collection_method (state : State.t) ~code ~method_name ~arguments ~at ~owner ~known =
  elements_walked state arguments;
  State.refused state at (Typing_texts.unknown_collection_method_refusal ~text:(spelling code) ~method_name ~owner ~known);
  unknown (Written code) Refused

(* A typed Map's method: each key and value held to its type; `get` and
   `take` trap on a key the Map doesn't hold. The method and the count
   are read before any argument is walked. *)
and map_method (state : State.t) ~code ~key ~value ~method_name ~(arguments : Ast.element list) ~at ~span =
  let map = Kava_types.Map_of (key, value) in
  let map_name = Typing_shapes.written_name map in
  let keyed () = each_held ~is_key_place:true state ~arguments:(List.filteri (fun index _ -> index < 1) arguments) ~shape:key ~place:("the " ^ map_name ^ "'s key") in
  match (method_name, List.length arguments) with
  | ("get" | "take"), 1 ->
    keyed ();
    State.add_trap state ~at ~span ~operator:(State.token_before state at) ~operation:(Item_trap Missing);
    Declared value
  | ("has" | "delete"), 1 ->
    keyed ();
    Declared Boolean
  | "set", 2 ->
    keyed ();
    each_held ~is_key_place:false state ~arguments:(List.filteri (fun index _ -> index >= 1) arguments) ~shape:value ~place:("the " ^ map_name ^ "'s value");
    Declared map
  | ("keys" | "values"), 0 -> unknown (Written code) (Map_iterator (map, code))
  | _ -> unknown_collection_method state ~code ~method_name ~arguments ~at ~owner:map ~known:Typing_texts.map_methods_known

(* A typed Set's method: each item held to its type. *)
and set_method (state : State.t) ~code ~item ~method_name ~(arguments : Ast.element list) ~at =
  let set = Kava_types.Set_of item in
  match (method_name, List.length arguments) with
  | ("has" | "delete" | "add"), 1 ->
    each_held ~is_key_place:true state ~arguments ~shape:item ~place:("the " ^ Typing_shapes.written_name set ^ "'s item");
    if method_name = "add" then Declared set else Declared Boolean
  | _ -> unknown_collection_method state ~code ~method_name ~arguments ~at ~owner:set ~known:Typing_texts.set_methods_known

(* kava's conversions: `toI32`, `toI64`, `toNumber`, `divTrunc`,
   `divFloor`, `wrapI32`, `wrapI64` and `indexOfFrom`, at the name's
   place. *)
and conversion_type (state : State.t) ~code ~conversion ~(arguments : Ast.element list) ~at ~span =
  let refuse_arguments why (known : known) =
    elements_walked state arguments;
    State.refused state at why;
    known
  in
  match conversion with
  | "wrapI64" -> refuse_arguments Typing_texts.wrap_i64_refusal (Declared (Whole I64))
  | "wrapI32" -> (
    match arguments with
    | [ Single value ] ->
      let is_number : bool = match free state value with Declared shape | Plain shape -> Typing_shapes.is_numeric shape | Literal -> true | _ -> false in
      if is_number then State.add_trap state ~at ~span ~operator:at ~operation:(Integer_trap (Wrapped, I32)) else State.refused state at (Typing_texts.wrap_value_refusal (spelling value));
      Declared (Whole I32)
    | _ -> refuse_arguments (Typing_texts.one_value_refusal "wrapI32") (Declared (Whole I32)))
  | "indexOfFrom" ->
    ignore (builtin_read state ~builtin:(Of_global conversion) ~arguments ~at ~receiver:Unspelled);
    Declared (Whole I64)
  | "divTrunc" | "divFloor" -> (
    let rounding : Trap.integer_operation = if conversion = "divTrunc" then Divided else Floored in
    match arguments with
    | [ Single left; Single right ] -> (
      let known = binary state ~operator:Subtract ~left:(Code left) ~right:(Code right) ~at ~span:{ start_offset = span.start; end_offset = span.stop } ~want:Free ~trap:`Untrapped in
      match known with
      | Declared (Whole integer_type) ->
        State.add_trap state ~at ~span ~operator:at ~operation:(Integer_trap (rounding, integer_type));
        known
      | _ ->
        State.refused state at (Typing_texts.integer_quotient_refusal ~text:(spelling code) known);
        Declared (Whole I64))
    | _ -> refuse_arguments (Typing_texts.two_values_refusal conversion) (Declared (Whole I64)))
  | _ -> (
    let target : Kava_types.shape = match conversion with "toI32" -> Whole I32 | "toI64" -> Whole I64 | _ -> Number in
    match arguments with
    | [ Single value ] -> (
      let known = free state value in
      let source = match known with (Declared shape | Plain shape) when Typing_shapes.is_numeric shape -> Some shape | Literal -> Some Number | _ -> None in
      match source with
      | Some shape ->
        let is_kept : bool = target = Number || target = shape || (target = Whole I64 && shape = Whole I32) in
        let operation : Trap.operation =
          match (is_kept, target) with
          | true, Whole integer_type -> Kept (Kept_integer integer_type)
          | true, _ -> Kept Kept_number
          | false, Whole integer_type -> Integer_trap (Converted, integer_type)
          | false, _ -> invalid_arg "Typing_walk.conversion_type: a number is always kept"
        in
        State.add_trap state ~at ~span ~operator:at ~operation;
        Declared target
      | None ->
        let said =
          match Typing_texts.fit_refusal known { text = spelling value; is_division = is_quotient value; place = "`" ^ conversion ^ "`'s value"; shape = Number; is_key_place = false } with
          | Some why -> why
          | None -> Typing_texts.numberless_text (spelling value)
        in
        State.refused state at (Typing_texts.conversion_value_refusal ~said conversion);
        Declared target)
    | _ -> refuse_arguments (Typing_texts.one_value_refusal conversion) (Declared target))

(* A method of a typed array: a store's values held to its item type, the
   answers the rules know, and a refusal wherever the items would reach
   untyped code. Which arguments' walk is kept is chosen by the method
   before any is walked (the design's 4.2: `push`, `unshift` and `fill`
   hold their stores, every other method reads its arguments). *)
and array_method (state : State.t) ~code ~item ~method_name ~(arguments : Ast.element list) ~at ~receiver =
  comparator_placed state ~method_name ~arguments ~item;
  let array = Kava_types.Array_of item in
  let text () = spelling code in
  let hands_over = Typing_shapes.is_changeable item in
  let counted () =
    let has_spread : bool = List.exists (fun (argument : Ast.element) -> match argument with Spread _ -> true | Single _ -> false) arguments in
    match Coercions.arity_fault (Of_array method_name) { argument_count = List.length arguments; has_spread; receiver } with
    | Ok () -> ()
    | Error why -> State.said_refused state at why
  in
  match method_name with
  | "push" | "unshift" ->
    counted ();
    hold_stores state ~item ~arguments;
    Declared (Whole I64)
  | "fill" ->
    counted ();
    hold_stores state ~item ~arguments:(List.filteri (fun index _ -> index < 1) arguments);
    ignore (builtin_read ~skip:1 state ~builtin:(Of_array method_name) ~arguments ~at ~receiver);
    Declared array
  | _ -> (
    let given = builtin_read state ~builtin:(Of_array method_name) ~arguments ~at ~receiver in
    let handing = [ "pop"; "shift"; "concat"; "splice"; "map"; "forEach"; "reduce"; "find"; "flatMap"; "filter"; "some"; "every"; "findIndex" ] in
    let known_methods = "push" :: "unshift" :: "fill" :: "includes" :: "indexOf" :: "lastIndexOf" :: "join" :: "slice" :: "reverse" :: "sort" :: handing in
    if not (List.mem method_name known_methods) then begin
      State.refused state at (Typing_texts.unknown_array_method_refusal method_name array);
      unknown (Written code) Refused
    end
    else begin
      if hands_over && List.mem method_name handing then State.refused state at (Typing_texts.items_handed_refusal ~text:(text ()) array)
      else if hands_over && method_name = "sort" && arguments <> [] then (
        match arguments with [ Single (Function _) ] -> () | _ -> State.refused state at (Typing_texts.comparator_unseen_refusal ~text:(text ()) array));
      callbacks_held state ~method_name ~arguments ~given ~array ~at;
      match method_name with
      | "includes" | "some" | "every" -> Declared Boolean
      | "indexOf" | "lastIndexOf" | "findIndex" -> Declared (Whole I64)
      | "join" ->
        if State.is_held_code state then (
          match Coercions.check_operands Joined [ { evidence = Shaped item; text } ] with Ok () -> () | Error why -> State.coercion_refused state at why);
        Declared Text
      | "slice" | "filter" | "reverse" | "sort" -> Declared array
      | "pop" | "shift" | "find" -> unknown (Written code) May_be_undefined
      | "concat" ->
        let is_scalar_given : bool =
          List.exists (fun (known : known) -> match known with Declared (Array_of _) | Plain (Array_of _) -> false | Declared _ | Plain _ | Literal -> true | _ -> false) given
        in
        if is_scalar_given then begin
          let argument = match arguments with [ Single value ] -> spelling value | _ -> "its argument" in
          State.refused state at (Typing_texts.concat_scalar_refusal ~text:(text ()) ~argument);
          unknown (Written code) Refused
        end
        else if (not hands_over) && List.for_all (fun known -> known = Declared array) given then Declared array
        else unknown (Written code) New_untyped_array
      | "splice" -> unknown (Written code) New_untyped_array
      | "forEach" -> unknown (Written code) Is_undefined
      | _ -> unknown (Written code) Callback_answer
    end)

and hold_stores (state : State.t) ~item ~(arguments : Ast.element list) =
  items_held state ~items:arguments ~item ~place:("the " ^ Typing_shapes.written_name (Array_of item) ^ "'s item") ~is_key_place:false

(* A sort's comparator typed by its place: its two parameters the items,
   its answer a number (an integer array's own integer type). *)
and comparator_placed (state : State.t) ~method_name ~(arguments : Ast.element list) ~item =
  match (method_name, arguments) with
  | "sort", [ Single (Function definition) ] ->
    let is_two_plain : bool = definition.parameters.binding = Plain && List.length definition.parameters.names = 2 in
    if not is_two_plain then State.refused state definition.position Typing_texts.comparator_parameters_refusal
    else
      let parameters = Long_lists.map (fun (parameter : Ast.parameter_name) : Typing_shapes.parameter_types -> { name = parameter.name; shape = Some item; is_rest = false }) definition.parameters.names in
      let result : Typing_shapes.result_type = Typed_result (if Typing_shapes.is_numeric item then item else Number) in
      Hashtbl.replace state.placed definition.position.offset { name = None; parameters; result }
  | _ -> ()

(* A typed array's callback, held: written at the call, never given the
   array itself; `reduce`'s initial value is its untyped accumulator. *)
and callbacks_held (state : State.t) ~method_name ~(arguments : Ast.element list) ~(given : known list) ~array ~at =
  let walking = [ "forEach"; "map"; "filter"; "some"; "every"; "find"; "findIndex"; "flatMap" ] in
  let array_slot = if List.mem method_name walking then Some 2 else if method_name = "reduce" then Some 3 else None in
  let takes_callback : bool = List.mem method_name walking || method_name = "reduce" || method_name = "sort" in
  (match arguments with
   | Single (Function definition) :: _ -> (
     let count = match definition.parameters.binding with Plain -> Some (List.length definition.parameters.names) | Patterned { rest = Some _; _ } -> None | Patterned { items; rest = None } -> Some (List.length items) in
     match (array_slot, count) with
     | Some slot, Some taken when taken > slot ->
       let parameter = Option.map (fun (named : Ast.parameter_name) -> named.name) (List.nth_opt definition.parameters.names slot) in
       State.refused state at (Typing_texts.array_slot_refusal ~parameter array)
     | Some _, None -> State.refused state at (Typing_texts.rest_slot_refusal array)
     | _ -> ())
   | _ :: _ when takes_callback -> State.refused state at (Typing_texts.callback_placed_refusal method_name array)
   | _ -> ());
  match (method_name, arguments, given) with
  | "reduce", _ :: Single initial :: _, _ :: known :: _ ->
    Typing_locals.kept_typed state ~known ~text:(fun () -> spelling initial) ~place:Accumulated ~at:(fun () -> start_place initial at)
  | _ -> ()

(* Every call passes exactly its function's parameters (LANGUAGE.md,
   "Exactly N parameters"; the x23 review's F1): an argument past them is
   refused, at the first. A function whose parameters aren't plain names
   (a rest) isn't counted here. *)
and arity_held (state : State.t) ~function_name ~variable ~(arguments : Ast.element list) ~at =
  match Hashtbl.find_opt state.parameter_counts variable with
  | Some parameters -> (
    match List.nth_opt arguments parameters with
    | Some (Single value | Spread (value, _)) ->
      State.refused state (start_place value at) (Typing_texts.extra_argument_refusal ~function_name ~parameters ~arguments:(List.length arguments))
    | None -> ())
  | None -> ()

(* A call of a function the program declares. *)
(* No two arguments of a call give its typed parameters one array (Steve
   12-17, the x86 X3 design's Q2: "There's almost never a reason to pass the
   same array twice"): one argument's places (Ownership_freeze.reached) a
   path that starts another's, the same array or a value holding it. Only
   an argument that names a place (a name, a field, an item) is judged: a
   fresh value, `[...xs]` or a call's answer, is a new array. And only
   one whose type is an array or may hold one (a record's field, a
   Map's value, at any depth) is judged, so `dot(v, v)` of a record of
   numbers stays; one whose places are Undecided is passed by. Two items
   (`xs[i]`, `xs[j]`) are never judged one place, as their keys aren't
   known; an array and an item of it are. A backend
   may then treat two array parameters as two arrays. *)
and shared_arguments_held (state : State.t) ~function_name ~(arguments : Ast.element list) ~filled ~at =
  (* An argument that names a place: a name, a field or an item of one. A
     fresh value (a literal, a copy, a call's answer) is a new array. *)
  let rec is_place (code : Ast.expression) : bool =
    match code with
    | Name _ -> true
    | Member { receiver; _ } | Index { receiver; _ } -> is_place receiver
    | _ -> false
  in
  let rec may_hold_array (shape : Kava_types.shape) : bool =
    match shape with
    | Array_of _ -> true
    | Record fields -> List.exists (fun (_, field) -> may_hold_array field) fields
    | Map_of (_, value) -> may_hold_array value
    | Number | Whole _ | Text | Boolean | Big | Set_of _ | Instance _ | Union _ -> false
  in
  let rec starts (a : Ownership_freeze.step list) (b : Ownership_freeze.step list) : bool =
    match (a, b) with
    | [], _ -> true
    | Ownership_freeze.Field x :: a, Ownership_freeze.Field y :: b -> String.equal x y && starts a b
    | _ :: _, _ :: _ -> false
    | _ :: _, [] -> false
  in
  let held =
    List.rev
      (List.fold_left2
         (fun found (argument : Ast.element) (typed : Typing_shapes.parameter_types option) ->
           match (argument, typed) with
           | Single value, Some { name = parameter; shape = Some shape; is_rest = false } when may_hold_array shape -> (
             if not (is_place value) then found
             else match Ownership_freeze.reached value with Paths (_ :: _ as paths) -> (value, parameter, paths) :: found | _ -> found)
           | _ -> found)
         [] arguments filled)
  in
  (* The earlier arguments' places, by their root's binding. *)
  let by_root = Hashtbl.create 8 in
  let rec check = function
    | [] -> ()
    | (value, parameter, paths) :: rest -> (
      let clash (root, steps) =
        List.find_opt
          (fun (earlier, _, _) -> starts steps earlier || starts earlier steps)
          (Option.value ~default:[] (Hashtbl.find_opt by_root (Binding.to_int root)))
      in
      match List.find_map clash paths with
      | Some (_, first_value, first) ->
        State.refused state
          (match first_place value with Some place -> place | None -> at)
          (Typing_texts.shared_arguments_refusal ~function_name ~first ~second:parameter ~first_text:(spelling first_value) ~second_text:(spelling value))
      | None ->
        List.iter
          (fun (root, steps) ->
            let key = Binding.to_int root in
            Hashtbl.replace by_root key ((steps, value, parameter) :: Option.value ~default:[] (Hashtbl.find_opt by_root key)))
          paths;
        check rest)
  in
  check held

and direct_call (state : State.t) ~function_name ~(signature : Typing_shapes.function_types) ~(arguments : Ast.element list) ~at =
  let filled = Typing_shapes.filled_parameters signature (List.length arguments) in
  List.iter2
    (fun (argument : Ast.element) (typed : Typing_shapes.parameter_types option) ->
      match (argument, typed) with
      | Single value, Some { name = parameter; shape = Some shape; is_rest } ->
        let place = if is_rest then "an item of `" ^ function_name ^ "`'s rest parameter `" ^ parameter ^ "`" else "`" ^ function_name ^ "`'s parameter `" ^ parameter ^ "`" in
        argument_held state ~code:value ~place ~shape ~is_rest
      | Spread (value, spread_at), Some { shape = Some _; _ } ->
        ignore (free state value);
        State.refused state spread_at (Typing_texts.spread_parameters_refusal function_name)
      | _ ->
        let place =
          match typed with
          | Some { name = parameter; _ } -> Untyped_parameter_place (function_name, parameter)
          | None when signature.parameters = [] -> Untyped_parameters function_name
          | None -> Parameter_missing function_name
        in
        untyped_reached state ~values:[ argument ] ~place)
    arguments filled;
  shared_arguments_held state ~function_name ~arguments ~filled ~at;
  List.iteri
    (fun index (parameter : Typing_shapes.parameter_types) ->
      match parameter with
      | { name; shape = Some shape; is_rest = false } when index >= List.length arguments ->
        State.refused state at (Typing_texts.missing_argument_refusal ~function_name ~parameter:name shape)
      | _ -> ())
    signature.parameters;
  match signature.result with
  | Typed_result shape -> Declared shape
  | Void_result -> unknown Unnamed (Call_void { callee = function_name; is_said = true })
  | Untyped_result -> unknown Unnamed (Call_untyped function_name)

(* ---- declarations and statements ---- *)

let expect_held (state : State.t) code (known : known) =
  if Array.length state.expect_spans > 0 && state.frames = [] then
    match first_place code with
    | None -> ()
    | Some at -> (
      match State.expect_span_at state at.offset with
      | Some span ->
        Hashtbl.replace state.expects_met span.start ();
        if not (known = Declared Boolean || known = Plain Boolean) then State.refused state at (Typing_texts.expect_refusal ~text:(spelling code) known)
      | None -> ())

let typed_name (state : State.t) ~(slot : Ast.slot) ~at ~shape =
  match slot with
  | Local { binding = variable; _ } ->
    State.with_declared state at variable;
    State.bound state variable (Typed shape)
  | _ -> ()

let declaration (state : State.t) ~(binding : Ast.binding) ~(declarator : Ast.declarator) =
  State.move_here state declarator.position;
  (match declarator.pattern with
   | Leaf (To_name (_, Local { binding = variable; _ }, at)) ->
     state.narrowed <- Typing_narrowing.killed state.narrowed variable;
     State.with_declared state at variable
   | _ -> ());
  match declarator.pattern with
  | Leaf (To_name (local, Local { binding = variable; _ }, at)) -> (
    match Hashtbl.find_opt state.typed_names at.offset with
    | Some shape -> (
      State.bound state variable (Typed shape);
      match declarator.init with
      | Some value -> place_held ~is_key_place:false state ~code:value ~place:("`" ^ local ^ "`") ~shape
      | None -> State.refused state at (Typing_texts.valueless_refusal local shape))
    | None -> (
      match (declarator.init, class_part_name local) with
      | Some init, Some class_name ->
        state.in_class <- Some class_name;
        ignore (free state init);
        state.in_class <- None;
        State.bound state variable (Local (unknown (Named local) Class_part))
      | Some (Function definition), None when binding = Const ->
        let signature = { (State.signature_at state definition.position) with name = Some local } in
        named_function_noted state variable signature definition;
        State.bound state variable (Callable signature);
        State.function_met state definition
      | Some value, None ->
        let known = free state value in
        State.bound state variable (Local known)
      | None, _ -> State.bound state variable (Local Unassigned)))
  | Leaf (To_name (local, _, _)) -> (
    match declarator.init with
    | Some value ->
      let at = start_place value state.here in
      let known = free state value in
      Typing_locals.kept_typed state ~known ~text:(fun () -> spelling value) ~place:(Free_name local) ~at:(fun () -> at)
    | None -> ())
  | pattern -> (
    match declarator.init with
    | Some value -> (
      match free state value with
      | Declared shape -> take_apart state ~pattern ~shape ~at:declarator.position ~is_loop_head:false
      | _ -> pattern_unknown state pattern Bound_by_pattern)
    | None -> pattern_unknown state pattern Bound_by_pattern)

let check_return (state : State.t) value =
  match state.frames with
  | { role = Comparator_role; result = Typed_result shape; _ } :: _ ->
    let known = free state value in
    let is_integer : bool = match known with Declared found | Plain found -> Typing_shapes.is_integer found | _ -> false in
    if not (Typing_shapes.is_fit known shape || known = Literal || is_integer) then
      State.refused state (start_place value state.here) (Typing_texts.comparator_answer_refusal (spelling value))
  | { function_name; result = Typed_result shape; _ } :: _ -> place_held ~is_key_place:false state ~code:value ~place:(Typing_texts.result_place function_name) ~shape
  | { function_name; result = Void_result; _ } :: _ -> (
    match value with Undefined -> () | _ -> State.refused state (start_place value state.here) (Typing_texts.void_return_refusal function_name))
  | { function_name; _ } :: _ ->
    let at = start_place value state.here in
    let known = discarded state value in
    Typing_locals.kept_typed state ~known ~text:(fun () -> spelling value) ~place:(Function_result function_name) ~at:(fun () -> at)
  | [] -> ignore (free state value)

let iterated_item (state : State.t) (iterable : Ast.expression) : known =
  let is_written_here : bool = match iterable with Array_lit _ -> true | _ -> false in
  match iterable with
  (* A Map's iterator walks the Map in place. *)
  | Call { callee = Member { receiver; key = ("entries" | "keys" | "values") as part; _ }; arguments = []; position; span } ->
    iterator_items state ~iterable ~receiver ~part ~position ~span
  | _ -> (
    match free state iterable with
    | Declared (Set_of item) -> Declared (Array_of item)
    | Plain (Array_of item) when is_written_here -> Declared (Array_of item)
    | Declared Text | Plain Text -> Declared (Array_of Text)
    | found -> found)

(* Whether a statement leaves the rest of its block on every path, for
   narrowing: it ends (return, a throw, statement_ends' compounds), or it
   jumps out by an unlabelled `break` or `continue`, alone or as each arm
   of an if or the last of a block. Sound because the loop or switch such a
   jump leaves puts its head's facts back after its body. A labelled break
   is left out: a labelled block keeps no head's facts. *)
let rec leaves (code : Ast.statement) : bool =
  statement_ends code
  ||
  match code with
  | Break None | Continue None -> true
  | If (_, yes, no) -> leaves yes && leaves no
  | Block_statement inner -> leaves_last inner.statements
  | _ -> false

and leaves_last (codes : Ast.statement list) : bool =
  match List.rev (List.filter (fun (code : Ast.statement) -> match code with Function_declaration _ -> false | _ -> true) codes) with
  | last :: _ -> leaves last
  | [] -> false

(* A loop's (or a switch's or a try's) facts at its head: those in force
   less every name it gives a value anywhere, so a write in a later
   iteration kills a read earlier in the text. *)
let loop_entered (state : State.t) (assigned : Binding.t list) =
  state.narrowed <- List.fold_left Typing_narrowing.killed state.narrowed assigned;
  state.narrowed

let rec block (state : State.t) (code : Ast.block) = statements state code.statements

and statements (state : State.t) (codes : Ast.statement list) =
  let outer_pending = state.pending in
  List.iter
    (fun (each : Ast.statement) ->
      match each with
      | Function_declaration { definition; slot = Local { binding = variable; _ } } ->
        let signature = { (State.signature_at state definition.position) with name = Some definition.name } in
        named_function_noted state variable signature definition;
        State.bound state variable (Callable signature)
      | Declare (_, declarators) ->
        List.iter
          (fun (declarator : Ast.declarator) ->
            match declarator.pattern with
            | Leaf (To_name (_, Local { binding = variable; _ }, at)) -> state.pending <- State.Bindings.add variable at state.pending
            | _ -> ())
          declarators
      | _ -> ())
    codes;
  List.iter (statement state) codes;
  state.pending <- outer_pending

and statement (state : State.t) (code : Ast.statement) =
  match code with
  | Expression value ->
    let known = discarded state value in
    expect_held state value known
  | Declare (binding, declarators) ->
    List.iter
      (fun (declarator : Ast.declarator) ->
        declaration state ~binding ~declarator;
        match declarator.pattern with
        | Leaf (To_name (_, Local { binding = variable; _ }, _)) -> state.pending <- State.Bindings.remove variable state.pending
        | _ -> ())
      declarators
  | Function_declaration { definition; _ } -> State.function_met state { definition with name = Some definition.name }
  | If (test, yes, no) ->
    ignore (free state test);
    let before = state.narrowed in
    let proof = Typing_narrowing.proves state test in
    state.narrowed <- Typing_narrowing.refined before proof.when_true;
    statement state yes;
    let after_yes = state.narrowed in
    state.narrowed <- Typing_narrowing.refined before proof.when_false;
    statement state no;
    let after_no = state.narrowed in
    state.narrowed <-
      (match (leaves yes, leaves no) with
       | true, true -> before
       | true, false -> after_no
       | false, true -> after_yes
       | false, false -> Typing_narrowing.joined after_yes after_no)
  | While loop ->
    let entry = loop_entered state (Typing_narrowing.assigned [ Expression loop.test; loop.body ]) in
    ignore (free state loop.test);
    let proof = Typing_narrowing.proves state loop.test in
    if loop.order = Test_first then state.narrowed <- Typing_narrowing.refined state.narrowed proof.when_true else state.narrowed <- entry;
    statement state loop.body;
    state.narrowed <- entry
  | For loop ->
    statement state loop.init;
    let parts = List.filter_map (Option.map (fun (part : Ast.expression) : Ast.statement -> Expression part)) [ loop.test; loop.update ] in
    let entry = loop_entered state (Typing_narrowing.assigned (loop.body :: parts)) in
    Option.iter (fun test -> ignore (free state test)) loop.test;
    (match loop.test with Some test -> state.narrowed <- Typing_narrowing.refined state.narrowed (Typing_narrowing.proves state test).when_true | None -> ());
    let in_body = state.narrowed in
    (* The update runs after the body, which may have given a name a new
       value: it is read under the loop's head facts alone. *)
    state.narrowed <- entry;
    Option.iter (fun update -> ignore (discarded state update)) loop.update;
    state.narrowed <- in_body;
    statement state loop.body;
    state.narrowed <- entry
  | For_of loop ->
    let known = iterated_item state loop.iterable in
    let entry = loop_entered state (Typing_narrowing.assigned [ For_of { loop with iterable = Undefined } ]) in
    (match (known, loop.pattern) with
     | Declared (Array_of item), Leaf (To_name (_, slot, at)) -> typed_name state ~slot ~at ~shape:item
     | Declared (Map_of (key_type, value_type)), Array_pattern ([ Item { pattern = Leaf (To_name (_, key_slot, key_at)); default = None };
                                                                  Item { pattern = Leaf (To_name (_, value_slot, value_at)); default = None } ], None) ->
       typed_name state ~slot:key_slot ~at:key_at ~shape:key_type;
       typed_name state ~slot:value_slot ~at:value_at ~shape:value_type
     | Declared (Array_of item), pattern -> take_apart state ~pattern ~shape:item ~at:loop.position ~is_loop_head:true
     | _, pattern ->
       let is_plain_name : bool = match pattern with Leaf (To_name _) -> true | _ -> false in
       let why =
         match (known, loop.iterable) with
         | _, Array_lit _ when not is_plain_name -> Loop_head_rows
         | _, Array_lit _ -> Loop_head_item
         | Declared (Map_of _), _ -> Entry_taken_apart
         | _ -> Unknown_item
       in
       pattern_unknown state pattern why);
    statement state loop.body;
    state.narrowed <- entry
  | Block_statement inner -> block state inner
  | Return value -> check_return state value
  | Throw (value, at) when State.is_typed_code state ->
    ignore (free state value);
    State.refused state at Typing_texts.throw_refusal
  | Throw (value, thrown_at) ->
    let at = start_place value thrown_at in
    let known = free state value in
    Typing_locals.kept_typed state ~known ~text:(fun () -> spelling value) ~place:Thrown ~at:(fun () -> at)
  | Try { handler; _ } when State.is_typed_code state ->
    let at = match handler with Some clause -> clause.position | None -> state.here in
    State.refused state at Typing_texts.try_refusal
  | Try { block = tried; handler; finalizer } ->
    state.narrowed <- loop_entered state (Typing_narrowing.assigned [ code ]);
    block state tried;
    (match handler with
     | Some { bound = Some (pattern, _); body; _ } ->
       pattern_unknown state pattern Caught;
       block state body
     | Some { bound = None; body; _ } -> block state body
     | None -> ());
    Option.iter (block state) finalizer
  | Switch switch ->
    let discriminant_known = free state switch.discriminant in
    (match (switch.discriminant, discriminant_known) with
     | Member { receiver; key = "tag"; position; _ }, Declared Text when Hashtbl.mem state.tag_reads position.offset ->
       State.refused state (start_place receiver position)
         (Typing_texts.union_switch_refusal ~text:(spelling switch.discriminant) (Hashtbl.find state.tag_reads position.offset))
     | _ -> ());
    let entry = loop_entered state (Typing_narrowing.assigned [ code ]) in
    List.iter
      (fun (each : Ast.case) ->
        state.narrowed <- entry;
        Option.iter (fun test -> ignore (free state test)) each.test;
        statements state each.statements)
      switch.cases;
    state.narrowed <- entry
  | Labelled (_, body) -> statement state body
  | Break _ | Continue _ | Empty -> ()

(* ---- function bodies ---- *)

let first_index name names =
  let rec find index = function [] -> 0 | each :: rest -> if each = name then index else find (index + 1) rest in
  find 0 names

let function_walked (state : State.t) (definition : Ast.function_definition) =
  let placed = Hashtbl.find_opt state.placed definition.position.offset in
  let signature = match placed with Some by_place -> by_place | None -> State.signature_at state definition.position in
  let function_name : function_name =
    match (placed, definition.name) with Some _, _ -> Comparator | None, None -> Anonymous | None, Some named -> Named_function named
  in
  let owner = state.in_class in
  let is_owner_typed : bool = match owner with Some class_name -> State.is_typed_class state class_name | None -> false in
  let outer_here = state.here and outer_pending = state.pending and outer_frames = state.frames in
  state.here <- definition.position;
  state.in_class <- None;
  state.pending <- State.Bindings.empty;
  let proofs =
    Long_lists.map
      (fun (parameter : Ast.parameter_name) : Typing_facts.parameter ->
        let variable = Binding.nth definition.base (first_index parameter.name definition.locals) in
        let typed = List.find_opt (fun (each : Typing_shapes.parameter_types) -> each.name = parameter.name) signature.parameters in
        let binding : State.binding =
          match (typed, owner) with
          | _, Some class_name when parameter.name = "this" && is_owner_typed -> Typed (Instance class_name)
          | Some { shape = Some shape; _ }, _ -> Typed shape
          | _ -> Parameter
        in
        (match typed with
         | Some { shape = Some (Array_of _); is_rest = true; _ } -> ()
         | Some { shape = Some shape; is_rest = true; _ } -> State.refused state definition.position (Typing_texts.rest_type_refusal ~parameter:parameter.name shape)
         | _ -> ());
        State.bound state variable binding;
        { name = parameter.name; position = parameter.position; shape = (match binding with Typed shape -> Some shape | _ -> None); required_range = None })
      definition.parameters.names
  in
  let result : Typing_facts.result =
    match signature.result with
    | Typed_result shape -> Value shape
    | Void_result -> Void
    | Untyped_result -> if is_body_valueless state definition.statements then Void else Untyped
  in
  state.facts <- Typing_facts.signature_added state.facts definition.number { name = definition.name; position = definition.position; parameters = proofs; result };
  state.frames <- { function_name; role = (match placed with Some _ -> Comparator_role | None -> Written_role); result = signature.result } :: state.frames;
  (* No fact enters a function: it may run after the name is given a new value. *)
  let outer_narrowed = state.narrowed in
  state.narrowed <- Typing_narrowing.B.empty;
  statements state definition.statements;
  state.narrowed <- outer_narrowed;
  (match signature.result with
   | Typed_result shape when not (ends definition.statements) -> State.refused state definition.position (Typing_texts.reaches_end_refusal function_name shape)
   | _ -> ());
  state.frames <- outer_frames;
  state.here <- outer_here;
  state.in_class <- owner;
  state.pending <- outer_pending

(* Each body met in the body just walked, walked in the order met, with
   what the walk held where it was written; its own bodies at its end. *)
let rec deferred_walked (state : State.t) =
  let queue = List.rev state.deferred in
  state.deferred <- [];
  List.iter
    (fun (met : State.deferred) ->
      let outer_frames = state.frames and outer_here = state.here and outer_class = state.in_class and outer_findings = state.findings in
      state.frames <- met.frames;
      state.here <- met.here;
      state.in_class <- met.in_class;
      state.findings <- [];
      function_walked state met.definition;
      deferred_walked state;
      Hashtbl.replace state.bodies met.number state.findings;
      state.frames <- outer_frames;
      state.here <- outer_here;
      state.in_class <- outer_class;
      state.findings <- outer_findings)
    queue

let program (state : State.t) (tree : Ast.program) =
  let rec has_union (shape : Kava_types.shape) : bool =
    match shape with
    | Union _ -> true
    | Array_of inner | Set_of inner -> has_union inner
    | Map_of (key, value) -> has_union key || has_union value
    | Record fields -> List.exists (fun (_, field) -> has_union field) fields
    | Number | Whole _ | Text | Boolean | Big | Instance _ -> false
  in
  let signed (types : Typing_shapes.function_types) : bool =
    List.exists (fun (p : Typing_shapes.parameter_types) -> match p.shape with Some shape -> has_union shape | None -> false) types.parameters
    || (match types.result with Typed_result shape -> has_union shape | Void_result | Untyped_result -> false)
  in
  state.has_unions <-
    Hashtbl.fold (fun _ shape found -> found || has_union shape) state.typed_names false
    || Hashtbl.fold (fun _ types found -> found || signed types) state.signatures false;
  if state.has_unions then
    Hashtbl.iter (fun binding () -> Hashtbl.replace state.closure_written binding ()) (Typing_narrowing.closure_written tree.statements);
  block state tree;
  deferred_walked state