(* The typed tree to wasm, one walk of each function's body (the wasm
   design's 3.1). It lowers exactly what Lower_refusals accepts; a form
   that check refuses is a bug here (invalid_arg).

   Evaluation order (the design's 3.9), the one rule: operands in source
   order, left to right; a callee's arguments in order; a compound
   assignment's target read before its right side. Nothing is hoisted.

   Locals and globals: a function's parameters are its first locals, in
   order; every other binding it declares gets one local of its kind when
   first met. A top-level binding is a global (index 0 is the runtime's
   heap global), so functions read it. A number literal takes its
   context's kind (a hint): an integer context's literal is an i64.const. *)

open Ast

module B = Program_facts.Binding_table

(* What the whole module's lowering shares: the facts, the functions'
   indexes, the runtime block's first index, the globals, the text
   constants and the runtime routines called. *)
type shared = {
  facts : Program_facts.t;
  runtime_first : int;
  globals : (int * Value_kind.t) B.t;
  mutable global_kinds : Value_kind.t list;  (* reversed, past the heap's *)
  mutable global_count : int;  (* global_kinds' length *)
  constants : Buffer.t;
  constant_addresses : (string, int) Hashtbl.t;
  runtime_calls : (int, unit) Hashtbl.t;
  census : Lower_traps.census;  (* each trap's outcome, as the checks are written *)
}

let start_index = 2

let function_index (shared : shared) binding =
  match B.find_opt shared.facts.functions binding with
  | Some (order, _) -> start_index + 1 + order
  | None -> invalid_arg "Lower: a call of no top-level function"

let shared_of_facts facts ~census =
  {
    facts;
    census;
    runtime_first = start_index + 1 + List.length facts.Program_facts.function_order;
    globals = B.create 16;
    global_kinds = [];
    global_count = 0;
    constants = Buffer.create 64;
    constant_addresses = Hashtbl.create 16;
    runtime_calls = Hashtbl.create 8;
  }

(* A text's address among the constants, from Memory_layout.data_start,
   interned once. *)
let constant_address shared text =
  match Hashtbl.find_opt shared.constant_addresses text with
  | Some address -> address
  | None ->
      let address = Memory_layout.data_start + Buffer.length shared.constants in
      Buffer.add_string shared.constants text;
      Hashtbl.replace shared.constant_addresses text address;
      address

type loop_labels = { exit_label : Code.Label.t; continue_label : Code.Label.t }

type context = {
  shared : shared;
  code : Code.t;
  locals : (int * Value_kind.t) B.t;
  mutable next_local : int;
  mutable local_types : Value_type.t list;  (* reversed, past the parameters *)
  mutable loops : loop_labels list;
  result : Value_kind.t option;
}

let add ctx instruction = Code.add ctx.code instruction
let numeric ctx op = add ctx (Wasm_instr.Numeric op)
let i32_const ctx n = add ctx (Wasm_instr.I32_const (Wasm_i32.of_int32 (Int32.of_int n)))

let runtime_call ctx offset =
  let index = ctx.shared.runtime_first + offset in
  Hashtbl.replace ctx.shared.runtime_calls index ();
  add ctx (Wasm_instr.Call (Func_index.of_int index))

let own_routine offset = Runtime.own_offset + offset

let new_typed_local ctx value_type =
  let index = ctx.next_local in
  ctx.next_local <- index + 1;
  ctx.local_types <- value_type :: ctx.local_types;
  index

let new_local ctx kind = new_typed_local ctx (Value_kind.value_type kind)

(* What Lower_traps' checks need of this function. *)
let emitter ctx : Lower_traps.emitter =
  {
    code = ctx.code;
    temporary = new_typed_local ctx;
    text_address = constant_address ctx.shared;
    trap_index =
      (fun () ->
        let index = ctx.shared.runtime_first + own_routine Runtime.trap_routine in
        Hashtbl.replace ctx.shared.runtime_calls index ();
        index);
  }

(* The trap kava proved at [position] that [is_wanted] picks, recorded. *)
let trap_taken ctx position ~is_wanted outcome = Lower_traps.taken ctx.shared.census position ~is_wanted outcome

let binding_kind_known ctx binding =
  match Program_facts.binding_kind ctx.shared.facts binding with
  | Some kind -> kind
  | None -> invalid_arg "Lower: a binding with no kind"

type place = Local_place of int * Value_kind.t | Global_place of int * Value_kind.t

let place_of_binding ctx binding =
  match B.find_opt ctx.locals binding with
  | Some (index, kind) -> Local_place (index, kind)
  | None ->
      if B.mem ctx.shared.facts.top_level binding then (
        match B.find_opt ctx.shared.globals binding with
        | Some (index, kind) -> Global_place (index, kind)
        | None ->
            let kind = binding_kind_known ctx binding in
            let index = 1 + ctx.shared.global_count in
            ctx.shared.global_kinds <- kind :: ctx.shared.global_kinds;
            ctx.shared.global_count <- ctx.shared.global_count + 1;
            B.replace ctx.shared.globals binding (index, kind);
            Global_place (index, kind))
      else
        let kind = binding_kind_known ctx binding in
        let index = new_local ctx kind in
        B.replace ctx.locals binding (index, kind);
        Local_place (index, kind)

let place_kind = function Local_place (_, k) | Global_place (_, k) -> k

let place_read ctx = function
  | Local_place (i, _) -> add ctx (Wasm_instr.Local_get (Local_index.of_int i))
  | Global_place (i, _) -> add ctx (Wasm_instr.Global_get (Global_index.of_int i))

let place_written ctx = function
  | Local_place (i, _) -> add ctx (Wasm_instr.Local_set (Local_index.of_int i))
  | Global_place (i, _) -> add ctx (Wasm_instr.Global_set (Global_index.of_int i))

let slot_binding = function Local { binding; _ } -> binding | _ -> invalid_arg "Lower: a name with no local slot"

let kind_or ~hint = function Some k -> k | None -> hint

(* The i32 of the value on the stack's truth, JavaScript's: a number is
   true unless 0, -0 or NaN. *)
let truth ctx kind =
  match (kind : Value_kind.t) with
  | Boolean_i32 -> ()
  | I64 -> add ctx (Wasm_instr.I64_const 0L); numeric ctx Numeric_op.I64_ne
  | F64 ->
      let x = new_local ctx Value_kind.F64 in
      add ctx (Wasm_instr.Local_tee (Local_index.of_int x));
      add ctx (Wasm_instr.F64_const 0.0);
      numeric ctx Numeric_op.F64_ne;
      add ctx (Wasm_instr.Local_get (Local_index.of_int x));
      add ctx (Wasm_instr.Local_get (Local_index.of_int x));
      numeric ctx Numeric_op.F64_eq;
      numeric ctx Numeric_op.I32_and

let arithmetic (kind : Value_kind.t) operator : Numeric_op.t option =
  match kind, operator with
  | F64, Add -> Some F64_add | F64, Subtract -> Some F64_sub | F64, Multiply -> Some F64_mul
  | F64, Divide -> Some F64_div
  | I64, Add -> Some I64_add | I64, Subtract -> Some I64_sub | I64, Multiply -> Some I64_mul
  | I64, Remainder -> Some I64_rem_s
  | _ -> None

let comparison (kind : Value_kind.t) operator : Numeric_op.t =
  match kind, operator with
  | F64, Strict_equal -> F64_eq | F64, Strict_not_equal -> F64_ne | F64, Less -> F64_lt
  | F64, Less_or_equal -> F64_le | F64, Greater -> F64_gt | F64, Greater_or_equal -> F64_ge
  | I64, Strict_equal -> I64_eq | I64, Strict_not_equal -> I64_ne | I64, Less -> I64_lt_s
  | I64, Less_or_equal -> I64_le_s | I64, Greater -> I64_gt_s | I64, Greater_or_equal -> I64_ge_s
  | Boolean_i32, Strict_equal -> I32_eq | Boolean_i32, Strict_not_equal -> I32_ne
  | Boolean_i32, Less -> I32_lt_u | Boolean_i32, Less_or_equal -> I32_le_u
  | Boolean_i32, Greater -> I32_gt_u | Boolean_i32, Greater_or_equal -> I32_ge_u
  | _ -> invalid_arg "Lower: not a comparison"

(* [left op right] of [kind] on the stack, the right just pushed; an
   integer operation checked by the trap kava proved at [position] that
   [is_wanted] picks (its operator's, or its compound assignment's or
   step's), when there is one. *)
let binary_applied ctx (kind : Value_kind.t) operator ~position ~is_wanted =
  match (match kind with I64 -> trap_taken ctx position ~is_wanted Lower_traps.Checked | _ -> None) with
  | Some trap -> Lower_traps.binary_checked (emitter ctx) ctx.shared.census trap operator
  | None ->
  match arithmetic kind operator with
  | Some op -> numeric ctx op
  | None -> (
      match kind, operator with
      | F64, Remainder -> runtime_call ctx (own_routine Runtime.remainder_routine)
      | _ -> invalid_arg "Lower: an operator Lower_refusals refuses")

(* Lowers [e], leaving its value; its kind, or None for a void call. A
   bare literal takes [hint]. *)
let rec value ctx ~(hint : Value_kind.t) (e : expression) : Value_kind.t option =
  let facts = ctx.shared.facts in
  match e with
  | Number (f, _) -> (
      match hint with
      | F64 -> add ctx (Wasm_instr.F64_const f); Some Value_kind.F64
      | I64 ->
          (* kava proves an integer context's literal whole; a fraction
             here is its bug, never truncated. *)
          if Float.of_int (Float.to_int f) <> f || Float.abs f > 9007199254740991.0 then
            failwith (Printf.sprintf "kava bug: the literal %h in an integer's place" f);
          add ctx (Wasm_instr.I64_const (Int64.of_float f)); Some Value_kind.I64
      | Boolean_i32 -> add ctx (Wasm_instr.F64_const f); Some Value_kind.F64)
  | Boolean b -> i32_const ctx (if b then 1 else 0); Some Value_kind.Boolean_i32
  | Name ("NaN", Global _, _) -> add ctx (Wasm_instr.F64_const Float.nan); Some Value_kind.F64
  | Name ("Infinity", Global _, _) -> add ctx (Wasm_instr.F64_const Float.infinity); Some Value_kind.F64
  | Name (_, slot, _) ->
      let place = place_of_binding ctx (slot_binding slot) in
      place_read ctx place;
      Some (place_kind place)
  | Unary { operator = Not; operand; _ } ->
      let kind = kind_or ~hint:Value_kind.F64 (value ctx ~hint:Value_kind.F64 operand) in
      truth ctx kind;
      numeric ctx Numeric_op.I32_eqz;
      Some Value_kind.Boolean_i32
  | Unary { operator = Negate; operand; position; _ } -> (
      let kind = kind_or ~hint (Node_kinds.natural facts e) in
      match kind with
      | I64 -> (
          let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Negated, _) -> true | _ -> false in
          match trap_taken ctx position ~is_wanted Lower_traps.Checked with
          | Some trap ->
              known ctx ~kind operand;
              Lower_traps.negated_checked (emitter ctx) ctx.shared.census trap;
              Some Value_kind.I64
          | None -> add ctx (Wasm_instr.I64_const 0L); known ctx ~kind operand; numeric ctx Numeric_op.I64_sub; Some Value_kind.I64)
      | _ -> known ctx ~kind:Value_kind.F64 operand; numeric ctx Numeric_op.F64_neg; Some Value_kind.F64)
  | Unary { operator = Plus; operand; _ } -> value ctx ~hint operand
  | Binary { operator; left; right; _ } when Node_kinds.is_comparison operator ->
      let kind =
        match Node_kinds.natural facts left with
        | Some k -> k
        | None -> kind_or ~hint:Value_kind.F64 (Node_kinds.natural facts right)
      in
      known ctx ~kind left;
      known ctx ~kind right;
      numeric ctx (comparison kind operator);
      Some Value_kind.Boolean_i32
  | Binary { operator; left; right; position; _ } ->
      let kind = kind_or ~hint (Node_kinds.natural facts e) in
      known ctx ~kind left;
      known ctx ~kind right;
      let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap ((Overflow | Remainder), _) -> true | _ -> false in
      binary_applied ctx kind operator ~position ~is_wanted;
      Some kind
  | Logical (operator, left, right) ->
      known ctx ~kind:Value_kind.Boolean_i32 left;
      let label = Code.if_ ctx.code (Block_type.Value Value_type.I32) in
      (match operator with
       | And -> known ctx ~kind:Value_kind.Boolean_i32 right; Code.else_ ctx.code label; i32_const ctx 0
       | Or -> i32_const ctx 1; Code.else_ ctx.code label; known ctx ~kind:Value_kind.Boolean_i32 right
       | Nullish -> invalid_arg "Lower: `??`");
      Code.end_ ctx.code label;
      Some Value_kind.Boolean_i32
  | Conditional (test, yes, no) ->
      tested ctx test;
      let kind = kind_or ~hint (Node_kinds.natural facts e) in
      let label = Code.if_ ctx.code (Block_type.Value (Value_kind.value_type kind)) in
      widened ctx ~kind yes;
      Code.else_ ctx.code label;
      widened ctx ~kind no;
      Code.end_ ctx.code label;
      Some kind
  | Call { callee = Member { receiver = Name ("Math", Global _, _); key; _ }; arguments; _ } ->
      List.iter (function Single a -> widened ctx ~kind:Value_kind.F64 a | Spread _ -> invalid_arg "Lower: a spread") arguments;
      (match key with
       | "floor" -> numeric ctx F64_floor | "ceil" -> numeric ctx F64_ceil | "trunc" -> numeric ctx F64_trunc
       | "abs" -> numeric ctx F64_abs | "sqrt" -> numeric ctx F64_sqrt
       | "min" -> numeric ctx F64_min | "max" -> numeric ctx F64_max
       | "fround" -> numeric ctx F32_demote_f64; numeric ctx F64_promote_f32
       | _ -> invalid_arg "Lower: a Math method Lower_refusals refuses");
      (* Where typing proves the answer an integer (Math.floor of an
         i64), the double is whole and inside ±(2^53 - 1): exact. *)
      (match kind_or ~hint:Value_kind.F64 (Node_kinds.natural facts e) with
       | I64 -> numeric ctx Numeric_op.I64_trunc_sat_f64_s; Some Value_kind.I64
       | F64 -> Some Value_kind.F64
       | Boolean_i32 -> failwith "kava bug: a Math method's answer is a boolean")
  (* kava's conversions, their traps at the name. toNumber keeps its value
     (exact: kava's integers are inside ±(2^53 - 1)); so do toI32 and toI64
     of an integer that fits, the same i64. A narrowing one (Converted) is
     checked on its value as a double, exact for an integer too. *)
  | Call { callee = Name ("toNumber", (Global _ | Undeclared), at); arguments = [ Single a ]; _ } ->
      ignore (trap_taken ctx at ~is_wanted:(function Trap.Kept _ -> true | _ -> false) Lower_traps.Kept);
      widened ctx ~kind:Value_kind.F64 a;
      Some Value_kind.F64
  | Call { callee = Name (("toI32" | "toI64"), (Global _ | Undeclared), at); arguments = [ Single a ]; _ } -> (
      let is_converted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Converted, _) -> true | _ -> false in
      match trap_taken ctx at ~is_wanted:is_converted Lower_traps.Checked with
      | Some trap ->
          widened ctx ~kind:Value_kind.F64 a;
          Lower_traps.converted_checked (emitter ctx) ctx.shared.census trap;
          Some Value_kind.I64
      | None ->
          ignore (trap_taken ctx at ~is_wanted:(function Trap.Kept _ -> true | _ -> false) Lower_traps.Kept);
          known ctx ~kind:Value_kind.I64 a;
          Some Value_kind.I64)
  | Call { callee = Name (_, slot, _); arguments; _ } ->
      let binding = slot_binding slot in
      let f =
        match B.find_opt facts.functions binding with
        | Some (_, f) -> f
        | None -> invalid_arg "Lower: a call of no top-level function"
      in
      let kinds = Array.of_list (Program_facts.parameter_kinds f) in
      List.iteri
        (fun i argument ->
          match argument with
          | Single a when i < Array.length kinds && kinds.(i) <> None -> known ctx ~kind:(Option.get kinds.(i)) a
          | _ -> invalid_arg "Lower: an argument with no parameter kind")
        arguments;
      add ctx (Wasm_instr.Call (Func_index.of_int (function_index ctx.shared binding)));
      Program_facts.result_kind facts binding
  | _ -> invalid_arg "Lower: an expression Lower_refusals refuses"

(* Lowers [e] as a value of [kind]; any other kind is kava's bug. *)
and known ctx ~kind e =
  match value ctx ~hint:kind e with
  | Some k when k = kind -> ()
  | _ -> failwith "kava bug: an operand's kind is not its operation's"

(* Lowers [e] as a value of [kind], an integer widened where kava's types
   take it as a number (a conditional's arm beside a number, Math's
   argument): exact, as kava's integers are inside ±(2^53 - 1). *)
and widened ctx ~kind e =
  match value ctx ~hint:kind e, kind with
  | Some k, _ when k = kind -> ()
  | Some Value_kind.I64, Value_kind.F64 -> numeric ctx Numeric_op.F64_convert_i64_s
  | _ -> failwith "kava bug: an operand's kind is not its operation's"

(* A test's truth as an i32. *)
and tested ctx e =
  let kind = kind_or ~hint:Value_kind.F64 (value ctx ~hint:Value_kind.F64 e) in
  truth ctx kind

let print_routine (kind : Value_kind.t) ~is_last =
  match kind, is_last with
  | (F64 | I64), true -> Runtime.print_number_routine
  | (F64 | I64), false -> Runtime.write_number_routine
  | Boolean_i32, true -> Runtime.print_boolean_routine
  | Boolean_i32, false -> Runtime.write_boolean_routine

(* console.log: every argument evaluated first, in order, each into a
   local (a call among them may print), then each written: a value then a
   space, the last a newline. A literal text is one constant with its
   separator. An i64 prints through f64: kava's i64 range is ±(2^53 - 1)
   (middle/kava_integers.mli, safe_integer_range), every value of which a
   double holds exactly. *)
type printed_value = Printed_text of string | Printed_local of int * Value_kind.t

let printed ctx arguments =
  let count = List.length arguments in
  let text_written text =
    i32_const ctx (constant_address ctx.shared text);
    i32_const ctx (String.length text);
    runtime_call ctx (own_routine Runtime.write_all_routine)
  in
  if count = 0 then text_written "\n";
  let evaluated =
    Long_lists.map
      (fun argument ->
        match argument with
        | Single (Text s) -> Printed_text s
        | Single e ->
            let kind =
              match kind_or ~hint:Value_kind.F64 (value ctx ~hint:Value_kind.F64 e) with
              | I64 -> numeric ctx Numeric_op.F64_convert_i64_s; Value_kind.F64
              | kind -> kind
            in
            let local = new_local ctx kind in
            add ctx (Wasm_instr.Local_set (Local_index.of_int local));
            Printed_local (local, kind)
        | Spread _ -> invalid_arg "Lower: a spread")
      arguments
  in
  List.iteri
    (fun i printed_value ->
      let is_last : bool = i = count - 1 in
      match printed_value with
      | Printed_text s -> text_written (s ^ if is_last then "\n" else " ")
      | Printed_local (local, kind) ->
          add ctx (Wasm_instr.Local_get (Local_index.of_int local));
          runtime_call ctx (own_routine (print_routine kind ~is_last)))
    evaluated

let combined ctx place operator value_expression ~position ~is_wanted =
  let kind = place_kind place in
  place_read ctx place;
  known ctx ~kind value_expression;
  binary_applied ctx kind operator ~position ~is_wanted;
  place_written ctx place

let statement_expression ctx (e : expression) =
  match e with
  | Assign { target = To_name (_, slot, _); operator; value = right; position; _ } -> (
      let place = place_of_binding ctx (slot_binding slot) in
      match operator with
      | Set -> known ctx ~kind:(place_kind place) right; place_written ctx place
      | Combine op ->
          let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Compound _, _) -> true | _ -> false in
          combined ctx place op right ~position ~is_wanted
      | Logically _ -> invalid_arg "Lower: a logical assignment")
  | Update { target = To_name (_, slot, _); step; position; _ } ->
      let place = place_of_binding ctx (slot_binding slot) in
      let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Stepped _, _) -> true | _ -> false in
      combined ctx place (match step with Increment -> Add | Decrement -> Subtract) (Number (1.0, Lexer.Integer))
        ~position ~is_wanted
  | Call { callee = Member { receiver = Name ("console", Global _, _); key = "log"; _ }; arguments; _ } ->
      printed ctx arguments
  | _ -> (
      match value ctx ~hint:Value_kind.F64 e with
      | Some _ -> add ctx Wasm_instr.Drop
      | None -> ())

let rec statement ctx (s : statement) =
  match s with
  | Expression e -> statement_expression ctx e
  | Declare (_, declarators) ->
      List.iter
        (fun (d : declarator) ->
          match d.pattern, d.init with
          | Leaf (To_name (_, slot, _)), Some init ->
              let place = place_of_binding ctx (slot_binding slot) in
              known ctx ~kind:(place_kind place) init;
              place_written ctx place
          | _ -> invalid_arg "Lower: a declaration Lower_refusals refuses")
        declarators
  | Function_declaration _ -> ()
  | If (test, yes, no) ->
      tested ctx test;
      let label = Code.if_ ctx.code Block_type.Empty in
      statement ctx yes;
      (match no with Empty -> () | _ -> Code.else_ ctx.code label; statement ctx no);
      Code.end_ ctx.code label
  | While { test; body; order = Test_first; _ } ->
      loop ctx ~test_first:(Some test) ~body ~update:None ~test_after:None
  | While { test; body; order = Test_after; _ } ->
      loop ctx ~test_first:None ~body ~update:None ~test_after:(Some test)
  | For { init; test; update; body; _ } ->
      statement ctx init;
      loop ctx ~test_first:test ~body ~update ~test_after:None
  | Block_statement { statements; _ } -> List.iter (statement ctx) statements
  | Return Undefined -> add ctx Wasm_instr.Return
  | Return e ->
      (match ctx.result with
       | Some kind -> known ctx ~kind e
       | None -> invalid_arg "Lower: a value returned from a void function");
      add ctx Wasm_instr.Return
  | Break None -> (match ctx.loops with l :: _ -> Code.br ctx.code l.exit_label | [] -> invalid_arg "Lower: break")
  | Continue None -> (match ctx.loops with l :: _ -> Code.br ctx.code l.continue_label | [] -> invalid_arg "Lower: continue")
  | Empty -> ()
  | _ -> invalid_arg "Lower: a statement Lower_refusals refuses"

(* A loop: an exit block, a loop, the test before the body (it leaves when
   false), the body in a continue block, the update, the test after, then
   back to the top. *)
and loop ctx ~test_first ~body ~update ~test_after =
  let exit_label = Code.block ctx.code Block_type.Empty in
  let top = Code.loop ctx.code Block_type.Empty in
  Option.iter (fun test -> tested ctx test; numeric ctx Numeric_op.I32_eqz; Code.br_if ctx.code exit_label) test_first;
  let continue_label = Code.block ctx.code Block_type.Empty in
  ctx.loops <- { exit_label; continue_label } :: ctx.loops;
  statement ctx body;
  ctx.loops <- List.tl ctx.loops;
  Code.end_ ctx.code continue_label;
  Option.iter (statement_expression ctx) update;
  (match test_after with
   | Some test -> tested ctx test; Code.br_if ctx.code top
   | None -> Code.br ctx.code top);
  Code.end_ ctx.code top;
  Code.end_ ctx.code exit_label

(* A function's lowered body: its parameters' kinds, its result's, its
   locals past the parameters, and its instructions. *)
type lowered = {
  parameters : Value_type.t list;
  results : Value_type.t list;
  locals : Value_type.t list;
  body : Wasm_instr.t array;
}

let finished ctx ~parameters =
  if ctx.result <> None then add ctx Wasm_instr.Unreachable;
  {
    parameters;
    results = (match ctx.result with Some k -> [ Value_kind.value_type k ] | None -> []);
    locals = List.rev ctx.local_types;
    body = Code.instructions ctx.code;
  }

let context shared ~result ~next_local =
  { shared; code = Code.create (); locals = B.create 16; next_local; local_types = []; loops = []; result }

let start shared (program : program) =
  let ctx = context shared ~result:None ~next_local:0 in
  List.iter (statement ctx) program.statements;
  finished ctx ~parameters:[]

let top_function shared (f : Program_facts.top_function) =
  let definition = f.definition in
  let kinds = Array.of_list (Program_facts.parameter_kinds f) in
  let result = match f.signature with Some { result = Some shape; _ } -> Value_kind.of_shape shape | _ -> None in
  let ctx = context shared ~result ~next_local:(List.length definition.parameters.names) in
  let parameters =
    Long_lists.mapi
      (fun i _ ->
        match if i < Array.length kinds then kinds.(i) else None with
        | Some kind ->
            B.replace ctx.locals (Binding.nth definition.base i) (i, kind);
            Value_kind.value_type kind
        | _ -> invalid_arg "Lower: a parameter with no kind")
      definition.parameters.names
  in
  List.iter (statement ctx) definition.statements;
  finished ctx ~parameters
