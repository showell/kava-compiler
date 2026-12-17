(* One walk of the typed tree into the IR (the X2 design's section 3), in
   kava's evaluation order (LANGUAGE.md 2.2: operands left to right,
   arguments in order, a compound's target read first), reading the
   lowering's facts: Node_kinds for each node's kind and each literal's,
   Constant_bindings for a name read as its literal, Trap_census for each
   check (Ir.trap_branch records Checked; an elided check is recorded
   Elided here, where nothing is written), If_conversion's plans under
   x86's budget. Every form X2's walk doesn't compile yet is refused by
   name (Refusals).

   X2 step 3 walks a program's top-level statements: integers and booleans
   in its bindings, every integer operator but the calls (divTrunc,
   divFloor, wrapI32, Math's), comparisons, the logicals and conditionals,
   if, while, do, for, break, continue, switch and console.log of
   integers, booleans and string literals. A function declaration and
   every call but console.log are refused until calls come, so no function
   reads a top-level binding, and each binding is a register here (globals
   move to .bss with the calls). *)

open Ast
open Refusals

(* An expression's value: an integer register, an integer known when
   compiling (a literal or a constant, written as an immediate where one
   fits), or a boolean register. *)
type value = Int of Ir.integer | Known of int64 | Bool of Ir.boolean

type local = Integer_local of Ir.integer | Boolean_local of Ir.boolean

(* A loop's or a switch's labels: where `break` goes, where `continue`
   goes (a switch has none), and the source's labels it carries. *)
type loop = { exit_label : Ir.label; continue_label : Ir.label option; labels : int list }

type context = {
  ir : Ir.t;
  facts : Program_facts.t;
  census : Trap_census.census;
  carried : Constant_bindings.carried;
  locals : (int, local) Hashtbl.t;  (* by Binding.to_int *)
  mutable loops : loop list;  (* innermost first *)
  mutable depth : int;  (* loop depth *)
  mutable place : Lexer.source_position option;  (* the last place met: a node that keeps none (`break`, `continue`) is refused there *)
}

(* x86's If_conversion budget: an integer's and a boolean's truth are a
   test and a setcc, cheap on every path (a number's joins in X3). *)
let budget : If_conversion.budget = { light_truths = (function Value_kind.Boolean | Integer -> true | _ -> false) }

let constant_kind ctx binding =
  Option.map (fun (c : Constant_bindings.constant) -> c.kind) (Constant_bindings.constant ctx.facts.constant_bindings ctx.carried binding)

let kava_bug what = failwith ("x86 bug: " ^ what)

(* Places the block [label], the block before falling into it. *)
let place ctx label =
  if Ir.is_open ctx.ir then Ir.terminate ctx.ir (Ir.Jump label);
  Ir.place ctx.ir label ~depth:ctx.depth

(* Ends the block with [terminator]; what follows in the source (dead
   after a break) goes in a fresh block nothing jumps to. *)
let ended ctx terminator =
  Ir.terminate ctx.ir terminator;
  Ir.place ctx.ir (Ir.new_label ctx.ir) ~depth:ctx.depth

let as_integer ctx (v : value) : Ir.integer =
  match v with Int r -> r | Known n -> Ir.constant ctx.ir n | Bool _ -> kava_bug "a boolean where an integer was wanted"

let as_boolean (v : value) : Ir.boolean = match v with Bool r -> r | Int _ | Known _ -> kava_bug "an integer where a boolean was wanted"

let fits_int32 (n : int64) : bool = Int64.compare n (Int64.of_int32 Int32.min_int) >= 0 && Int64.compare n (Int64.of_int32 Int32.max_int) <= 0

let as_source ctx (v : value) : Ir.source =
  match v with Known n when fits_int32 n -> Ir.Immediate (Int64.to_int32 n) | _ -> Ir.Register (as_integer ctx v)

(* Whether evaluating [e] can write a binding (an assignment, a step, a
   call): a value read before it is copied first, so it keeps what it read. *)
let rec writes (e : expression) : bool =
  match e with
  | Assign _ | Update _ | Call _ -> true
  | Unary { operand; _ } -> writes operand
  | Binary { left; right; _ } -> writes left || writes right
  | Logical (_, a, b) -> writes a || writes b
  | Conditional (a, b, c) -> writes a || writes b || writes c
  | _ -> false

(* [v] copied into a fresh register, so a later write of what it read
   leaves it. *)
let copied ctx (v : value) : value =
  match v with
  | Int r -> let d = Ir.integer_variable ctx.ir in Ir.move ctx.ir d r; Int d
  | Bool r -> let d = Ir.boolean_variable ctx.ir in Ir.boolean_move ctx.ir d r; Bool d
  | Known _ -> v

(* [v] kept as it is now, when [later] could write what it reads. *)
let kept ctx (v : value) ~(later : expression) : value = if writes later then copied ctx v else v

let overflow_message ctx trap =
  match ctx.census.messages trap with Trap_texts.Overflow_message s -> s | _ -> kava_bug "an overflow trap with no overflow message"

let zero_message ctx trap =
  match ctx.census.messages trap with
  | Trap_texts.Remainder_messages { zero } -> zero
  | _ -> kava_bug "a remainder trap with no remainder message"

let is_operation_trap (operation : Trap.operation) : bool = match operation with Trap.Integer_trap ((Trap.Overflow | Trap.Remainder), _) -> true | _ -> false
let is_compound_trap (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Trap.Compound _, _) -> true | _ -> false
let is_step_trap (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Trap.Stepped _, _) -> true | _ -> false

let arithmetic_operation (operator : binary_operator) : Ir.arithmetic option =
  match operator with Add -> Some Ir.Add | Subtract -> Some Ir.Subtract | Multiply -> Some Ir.Multiply | _ -> None

let bitwise_operation (operator : binary_operator) : Ir.bitwise option =
  match operator with
  | Bit_and -> Some Ir.And | Bit_or -> Some Ir.Or | Bit_exclusive_or -> Some Ir.Exclusive_or
  | Shift_left -> Some Ir.Shift_left | Shift_right -> Some Ir.Shift_right | Shift_right_unsigned -> Some Ir.Shift_right_unsigned
  | _ -> None

let ir_comparison (operator : binary_operator) : Ir.comparison =
  match operator with
  | Strict_equal -> Equal | Strict_not_equal -> Unequal | Less -> Less | Less_or_equal -> Less_or_equal
  | Greater -> Greater | Greater_or_equal -> Greater_or_equal
  | _ -> kava_bug "a comparison of no comparing operator"

(* [a op b] of integers, unchecked. *)
let plain ?into ctx (operator : binary_operator) a b position : value =
  match arithmetic_operation operator, operator with
  | Some op, _ -> Int (Ir.arithmetic ?into ctx.ir op (as_integer ctx a) (as_source ctx b))
  | None, Remainder -> Int (Ir.remainder ?into ctx.ir (as_integer ctx a) (as_integer ctx b))
  | None, _ -> refuse "an integer operator other than + - * % and the bitwise ones" (Some position)

(* [a op b] of integers at [position], checked by the trap kava proved
   there that [is_wanted] picks: elided (recorded here) where the census
   says no check is written, else its check's branch (Ir.trap_branch).
   The result goes [into] a variable when one is given (a compound
   assignment's or a step's binding: a trap ends the program, so writing
   it before the check changes nothing a run can see). *)
let integer_operation ?into ctx (operator : binary_operator) a b position ~is_wanted : value =
  match bitwise_operation operator with
  | Some op -> Int (Ir.bitwise ?into ctx.ir op (as_integer ctx a) (as_source ctx b))
  | None -> (
      match Trap_census.found ctx.census position ~is_wanted with
      | None -> plain ?into ctx operator a b position
      | Some trap when not (Trap_census.is_written ctx.census trap (Some operator)) ->
          Trap_census.recorded ctx.census trap Trap_census.Elided;
          plain ?into ctx operator a b position
      | Some trap -> (
          let integer_type = Trap_census.trap_integer_type trap in
          match operator, integer_type with
          | (Add | Subtract), _ | Multiply, I32 ->
              let d = Ir.arithmetic ?into ctx.ir (Option.get (arithmetic_operation operator)) (as_integer ctx a) (as_source ctx b) in
              Ir.trap_branch ctx.ir ctx.census trap ~message:(overflow_message ctx trap) (Outside (d, integer_type));
              Int d
          | Multiply, I64 -> Int (Ir.checked_product ?into ctx.ir ctx.census trap ~message:(overflow_message ctx trap) (as_integer ctx a) (as_source ctx b))
          | Remainder, _ ->
              let divisor = as_integer ctx b in
              Ir.trap_branch ctx.ir ctx.census trap ~message:(zero_message ctx trap) (Zero divisor);
              Int (Ir.remainder ?into ctx.ir (as_integer ctx a) divisor)
          | _ -> refuse "an integer operator other than + - * % and the bitwise ones" (Some position)))

let read ctx binding position : value =
  match Option.bind (Constant_bindings.constant ctx.facts.constant_bindings ctx.carried binding) Constant_bindings.number with
  | Some (Value_kind.Integer, v) -> Known (Int64.of_float v)
  | Some _ -> refuse "a number (f64)" (Some position)
  | None -> (
      match Hashtbl.find_opt ctx.locals (Binding.to_int binding) with
      | Some (Integer_local r) -> Int r
      | Some (Boolean_local r) -> Bool r
      | None -> refuse "a binding of a kind other than an integer or a boolean" (Some position))

(* The integer variable of [binding], for an operation to write [into]. *)
let integer_variable ctx binding : Ir.integer option =
  match Hashtbl.find_opt ctx.locals (Binding.to_int binding) with Some (Integer_local r) -> Some r | _ -> None

let stored ctx binding (v : value) position =
  match Hashtbl.find_opt ctx.locals (Binding.to_int binding) with
  | Some (Integer_local r) -> (
      match v with
      | Known n -> ignore (Ir.constant ~into:r ctx.ir n)
      | Int d when Ir.integer_number d = Ir.integer_number r -> ()
      | _ -> Ir.move ctx.ir r (as_integer ctx v))
  | Some (Boolean_local r) -> Ir.boolean_move ctx.ir r (as_boolean v)
  | None -> refuse "a write to a binding X2 doesn't compile" (Some position)

let is_console_log (e : expression) : bool =
  match e with Member { receiver = Name ("console", Global _, _); key = "log"; _ } -> true | _ -> false

let rec expression ctx (e : expression) : value =
  let facts = ctx.facts in
  (match expression_place e with Some p -> ctx.place <- Some p | None -> ());
  match e with
  | Number _ -> (
      match Node_kinds.literal facts e with
      | { kind = Value_kind.Integer; value } -> Known (Int64.of_float value)
      | _ -> refuse "a number (f64)" (expression_place e))
  | Boolean b -> Bool (Ir.boolean_constant ctx.ir b)
  | Name (_, Local { binding; _ }, position) -> read ctx binding position
  | Unary { operator = Plus; operand; _ } -> integer_only ctx e (fun () -> expression ctx operand)
  | Unary { operator = Not; operand; _ } -> Bool (Ir.boolean_not ctx.ir (tested ctx operand))
  | Unary { operator = Bit_not; operand; _ } -> Int (Ir.bit_not ctx.ir (as_integer ctx (expression ctx operand)))
  | Unary { operator = Negate; operand; position; _ } ->
      integer_only ctx e (fun () ->
          let x = expression ctx operand in
          let is_wanted (operation : Trap.operation) : bool = match operation with Trap.Integer_trap (Trap.Negated, _) -> true | _ -> false in
          match Trap_census.found ctx.census position ~is_wanted with
          | Some trap when Trap_census.is_written ctx.census trap None ->
              let d = Ir.negated ctx.ir (as_integer ctx x) in
              Ir.trap_branch ctx.ir ctx.census trap ~message:(overflow_message ctx trap) (Outside (d, Trap_census.trap_integer_type trap));
              Int d
          | Some trap -> Trap_census.recorded ctx.census trap Trap_census.Elided; Int (Ir.negated ctx.ir (as_integer ctx x))
          | None -> Int (Ir.negated ctx.ir (as_integer ctx x)))
  | Binary { operator; left; right; position; _ } when Node_kinds.is_comparison operator -> compared ctx operator left right position
  | Binary { operator; left; right; position; _ } ->
      integer_only ctx e (fun () ->
          let a = kept ctx (expression ctx left) ~later:right in
          let b = expression ctx right in
          integer_operation ctx operator a b position ~is_wanted:is_operation_trap)
  | Logical (((And | Or) as operator), left, right) -> logical ctx e operator left right
  | Conditional (test, yes, no) -> conditional ctx e test yes no
  | Assign { target = To_name (_, Local { binding; _ }, _); operator = Set; value; position; _ } ->
      let v = expression ctx value in
      stored ctx binding v position;
      v
  | Assign { target = To_name (name, (Local { binding; _ } as slot), place); operator = Combine operator; value; position; _ } ->
      let current = kept ctx (expression ctx (Name (name, slot, place))) ~later:value in
      let v = expression ctx value in
      let result = integer_operation ?into:(integer_variable ctx binding) ctx operator current v position ~is_wanted:is_compound_trap in
      stored ctx binding result position;
      result
  | Update { target = To_name (name, (Local { binding; _ } as slot), place); step; fixity; position; _ } ->
      let current = expression ctx (Name (name, slot, place)) in
      let before = match fixity with Postfix -> Some (copied ctx current) | Prefix -> None in
      let operator = match step with Increment -> Add | Decrement -> Subtract in
      let after = integer_operation ?into:(integer_variable ctx binding) ctx operator current (Known 1L) position ~is_wanted:is_step_trap in
      stored ctx binding after position;
      (match before with Some b -> b | None -> after)
  | Assign { position; _ } -> refuse "an assignment other than to a local binding (=, +=, -=, *=, %= and the bitwise ones)" (Some position)
  | Update { position; _ } -> refuse "a step of anything but a local binding" (Some position)
  | Call { position; _ } -> refuse "a call other than console.log (calls come next in X2)" (Some position)
  | Text _ | Template _ -> refuse "a string other than a literal console.log prints (X3)" (expression_place e)
  | _ -> refuse "an expression other than an integer's or a boolean's" (expression_place e)

(* [run ()], where [e] is an integer: a number's or another kind's is X3's. *)
and integer_only ctx e run : value =
  match Node_kinds.natural ctx.facts e with
  | Some Value_kind.Integer -> run ()
  | Some Value_kind.Number -> refuse "a number (f64) operation" (expression_place e)
  | _ -> refuse "an operation on something other than integers" (expression_place e)

(* The truth of [e]: a boolean itself, an integer unless 0. *)
and tested ctx (e : expression) : Ir.boolean =
  match Node_kinds.natural ctx.facts e with
  | Some Value_kind.Boolean -> as_boolean (expression ctx e)
  | Some Value_kind.Integer -> Ir.compare ctx.ir Unequal (as_integer ctx (expression ctx e)) (Immediate 0l)
  | _ -> refuse "the truth of something other than an integer or a boolean" (expression_place e)

and compared ctx operator left right position : value =
  match Node_kinds.compared ctx.facts ~operator left right with
  | Compared Value_kind.Integer ->
      let a = kept ctx (expression ctx left) ~later:right in
      let b = expression ctx right in
      Bool (Ir.compare ctx.ir (ir_comparison operator) (as_integer ctx a) (as_source ctx b))
  | Compared Value_kind.Boolean when operator = Strict_equal || operator = Strict_not_equal ->
      let a = kept ctx (expression ctx left) ~later:right in
      let b = expression ctx right in
      let equal = Ir.boolean_equal ctx.ir (as_boolean a) (as_boolean b) in
      Bool (if operator = Strict_equal then equal else Ir.boolean_not ctx.ir equal)
  | Never_equal ->
      ignore (expression ctx left);
      ignore (expression ctx right);
      Bool (Ir.boolean_constant ctx.ir (operator = Strict_not_equal))
  | Compared _ -> refuse "a comparison of numbers or strings (X3)" (Some position)

and logical ctx e operator left right : value =
  if Node_kinds.natural ctx.facts e <> Some Value_kind.Boolean then refuse "a logical of something other than booleans" (expression_place e);
  match
    If_conversion.planned ctx.facts ctx.census ~budget ~constant_kind:(constant_kind ctx) ~is_proved_read:(fun _ -> false) ~kind:Value_kind.Boolean e
  with
  | Combined ->
      let l = as_boolean (kept ctx (Bool (tested ctx left)) ~later:right) in
      let r = tested ctx right in
      Bool (if operator = And then Ir.boolean_and ctx.ir l r else Ir.boolean_or ctx.ir l r)
  | Guarded_read -> refuse "a guarded item read (arrays: X3)" (expression_place e)
  | Branch | Integer_of_test _ | Selected ->
      let result = Ir.boolean_variable ctx.ir in
      let l = tested ctx left in
      Ir.boolean_move ctx.ir result l;
      let right_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
      Ir.terminate ctx.ir (if operator = And then Branch (l, right_label, done_label) else Branch (l, done_label, right_label));
      Ir.place ctx.ir right_label ~depth:ctx.depth;
      Ir.boolean_move ctx.ir result (tested ctx right);
      place ctx done_label;
      Bool result

and conditional ctx e test yes no : value =
  let kind =
    match Node_kinds.natural ctx.facts e with
    | Some ((Value_kind.Integer | Value_kind.Boolean) as k) -> k
    | Some Value_kind.Number | None -> refuse "a number (f64) conditional (X3)" (expression_place e)
    | Some _ -> refuse "a conditional of something other than integers, booleans or numbers (X3)" (expression_place e)
  in
  let as_kind (v : value) : value = if kind = Value_kind.Integer then Int (as_integer ctx v) else v in
  match If_conversion.planned ctx.facts ctx.census ~budget ~constant_kind:(constant_kind ctx) ~is_proved_read:(fun _ -> false) ~kind e with
  | Integer_of_test { negated } ->
      let t = tested ctx test in
      let t = if negated then Ir.boolean_not ctx.ir t else t in
      if kind = Value_kind.Integer then Int (Ir.integer_of_boolean ctx.ir t) else Bool t
  | Selected ->
      let t = tested ctx test in
      let y = as_kind (expression ctx yes) in
      let n = as_kind (expression ctx no) in
      if kind = Value_kind.Integer then Int (Ir.integer_select ctx.ir t ~yes:(as_integer ctx y) ~no:(as_integer ctx n))
      else Bool (Ir.boolean_select ctx.ir t ~yes:(as_boolean y) ~no:(as_boolean n))
  | Branch | Combined | Guarded_read ->
      let t = tested ctx test in
      let yes_label = Ir.new_label ctx.ir and no_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
      Ir.terminate ctx.ir (Branch (t, yes_label, no_label));
      let result, assign =
        if kind = Value_kind.Integer then
          let r = Ir.integer_variable ctx.ir in
          (Int r, fun v -> Ir.move ctx.ir r (as_integer ctx v))
        else
          let r = Ir.boolean_variable ctx.ir in
          (Bool r, fun v -> Ir.boolean_move ctx.ir r (as_boolean v))
      in
      Ir.place ctx.ir yes_label ~depth:ctx.depth;
      assign (expression ctx yes);
      Ir.terminate ctx.ir (Jump done_label);
      Ir.place ctx.ir no_label ~depth:ctx.depth;
      assign (expression ctx no);
      place ctx done_label;
      result

(* console.log: every argument evaluated, in order, before any is
   written; one space between, then a line break. Adjacent texts are
   joined when compiling. *)
let printed ctx (arguments : element list) position =
  let rec values acc = function
    | [] -> List.rev acc
    | Spread (_, p) :: _ -> refuse "console.log of a spread argument" (Some p)
    | Single (Text s) :: rest -> values (`Text s :: acc) rest
    | Single e :: rest ->
        (* A step's or an assignment's kind is its binding's (None here);
           the walk refuses any other kind where it reads one. *)
        (match Node_kinds.natural ctx.facts e with
         | Some (Value_kind.Integer | Value_kind.Boolean) | None -> ()
         | Some _ -> refuse "console.log of anything but integers, booleans and string literals" (match expression_place e with Some p -> Some p | None -> Some position));
        let v = expression ctx e in
        let later = List.exists (function Single e -> writes e | Spread _ -> true) rest in
        let v = if later then copied ctx v else v in
        values (`Value v :: acc) rest
  in
  let pieces = values [] arguments in
  let pending = Buffer.create 16 in
  let flush () = if Buffer.length pending > 0 then begin Ir.print_text ctx.ir (Buffer.contents pending); Buffer.clear pending end in
  List.iteri
    (fun i piece ->
      if i > 0 then Buffer.add_char pending ' ';
      match piece with
      | `Text s -> Buffer.add_string pending s
      | `Value (Bool b) -> flush (); Ir.print_boolean ctx.ir b
      | `Value v -> flush (); Ir.print_integer ctx.ir (as_integer ctx v))
    pieces;
  Buffer.add_char pending '\n';
  flush ()

let declared ctx (d : declarator) =
  match d.pattern, d.init with
  | Leaf (To_name (_, Local { binding; _ }, _)), Some init -> (
      match Constant_bindings.constant ctx.facts.constant_bindings ctx.carried binding with
      | Some _ -> ()  (* a top-level constant: every read is its literal *)
      | None -> (
          match Program_facts.binding_kind ctx.facts binding with
          | Some Value_kind.Integer ->
              let v = expression ctx init in
              let r = Ir.integer_variable ctx.ir in
              Hashtbl.replace ctx.locals (Binding.to_int binding) (Integer_local r);
              stored ctx binding v d.position
          | Some Value_kind.Boolean ->
              let v = expression ctx init in
              let r = Ir.boolean_variable ctx.ir in
              Ir.boolean_move ctx.ir r (as_boolean v);
              Hashtbl.replace ctx.locals (Binding.to_int binding) (Boolean_local r)
          | _ -> refuse "a binding of a kind other than an integer or a boolean (X3)" (Some d.position)))
  | _ -> refuse "a declaration other than one name with its value" (Some d.position)

(* [e] for its effect alone, its value unread: a step in its prefix form,
   so no copy of the value before is kept. *)
let effect ctx (e : expression) =
  match e with
  | Update u -> ignore (expression ctx (Update { u with fixity = Prefix }))
  | _ -> ignore (expression ctx e)

let labelled ctx label =
  match List.find_opt (fun l -> List.mem label l.labels) ctx.loops with
  | Some l -> l
  | None -> refuse "a labelled `break` out of a statement other than a loop" ctx.place

let rec statement ctx (s : statement) =
  (match snd (statement_form s) with Some p -> ctx.place <- Some p | None -> ());
  match s with
  | Expression (Call { callee; arguments; position; _ }) when is_console_log callee -> printed ctx arguments position
  | Expression e -> effect ctx e
  | Declare ((Let | Const), declarators) -> List.iter (declared ctx) declarators
  | If (test, yes, no) -> (
      let is_target_local binding : bool = Hashtbl.mem ctx.locals (Binding.to_int binding) in
      match If_conversion.planned_step ctx.facts ~constant_kind:(constant_kind ctx) ~is_target_local s, yes with
      | Test_added, Expression (Update { target = To_name (name, (Local { binding; _ } as slot), place); step; position; _ }) ->
          let c = Ir.integer_of_boolean ctx.ir (tested ctx test) in
          let current = expression ctx (Name (name, slot, place)) in
          let operator = match step with Increment -> Add | Decrement -> Subtract in
          stored ctx binding (integer_operation ?into:(integer_variable ctx binding) ctx operator current (Int c) position ~is_wanted:is_step_trap) position
      | _ ->
          let t = tested ctx test in
          let yes_label = Ir.new_label ctx.ir and no_label = Ir.new_label ctx.ir and done_label = Ir.new_label ctx.ir in
          Ir.terminate ctx.ir (Branch (t, yes_label, no_label));
          Ir.place ctx.ir yes_label ~depth:ctx.depth;
          statement ctx yes;
          Ir.terminate ctx.ir (Jump done_label);
          Ir.place ctx.ir no_label ~depth:ctx.depth;
          statement ctx no;
          place ctx done_label)
  | While { test; body; order = Test_first; labels } -> loop ctx ~labels ~test_first:(Some test) ~body ~update:None ~test_after:None
  | While { test; body; order = Test_after; labels } -> loop ctx ~labels ~test_first:None ~body ~update:None ~test_after:(Some test)
  | For { init; test; update; body; labels; _ } ->
      statement ctx init;
      loop ctx ~labels ~test_first:test ~body ~update ~test_after:None
  | Block_statement { statements; _ } -> List.iter (statement ctx) statements
  | Break None -> (match ctx.loops with l :: _ -> ended ctx (Jump l.exit_label) | [] -> kava_bug "a break outside a loop")
  | Break (Some label) -> ended ctx (Jump (labelled ctx label).exit_label)
  | Continue None -> (
      match List.find_opt (fun l -> l.continue_label <> None) ctx.loops with
      | Some { continue_label = Some c; _ } -> ended ctx (Jump c)
      | _ -> kava_bug "a continue outside a loop")
  | Continue (Some _) -> refuse "a labelled `continue` (no program needs one)" ctx.place
  | Labelled (_, inner) -> statement ctx inner
  | Switch { discriminant; cases; _ } -> switched ctx discriminant cases
  | Empty -> ()
  | Return _ | Throw _ | Try _ | For_of _ | Function_declaration _ | Declare (Self_name, _) ->
      let form, place = statement_form s in
      refuse form place

and loop ctx ~labels ~test_first ~body ~update ~test_after =
  let top = Ir.new_label ctx.ir and continue_label = Ir.new_label ctx.ir and exit_label = Ir.new_label ctx.ir in
  ctx.depth <- ctx.depth + 1;
  place ctx top;
  Option.iter
    (fun test ->
      let c = tested ctx test in
      let body_label = Ir.new_label ctx.ir in
      Ir.terminate ctx.ir (Branch (c, body_label, exit_label));
      Ir.place ctx.ir body_label ~depth:ctx.depth)
    test_first;
  ctx.loops <- { exit_label; continue_label = Some continue_label; labels } :: ctx.loops;
  statement ctx body;
  ctx.loops <- List.tl ctx.loops;
  place ctx continue_label;
  Option.iter (effect ctx) update;
  (match test_after with
   | Some test -> Ir.terminate ctx.ir (Branch (tested ctx test, top, exit_label))
   | None -> Ir.terminate ctx.ir (Jump top));
  ctx.depth <- ctx.depth - 1;
  Ir.place ctx.ir exit_label ~depth:ctx.depth

(* A switch: the discriminant once; each case's test in written order,
   `===` to it, the first that holds jumping to its case; none holding,
   to the default wherever written, or out. Each case runs on into the
   next (fall-through); `break` leaves. *)
and switched ctx discriminant cases =
  if Node_kinds.arm_kind ctx.facts discriminant <> Some Value_kind.Integer then
    refuse "a `switch` on something other than an integer" (expression_place discriminant);
  let d = Ir.integer_variable ctx.ir in
  Ir.move ctx.ir d (as_integer ctx (expression ctx discriminant));
  let exit_label = Ir.new_label ctx.ir in
  let labels = Long_lists.map (fun _ -> Ir.new_label ctx.ir) cases in
  List.iter2
    (fun (case : case) case_label ->
      match case.test with
      | Some test -> (
          match Node_kinds.compared_kinds (Some Value_kind.Integer) (Node_kinds.arm_kind ctx.facts test) with
          | Compared Value_kind.Integer ->
              let c = Ir.compare ctx.ir Equal d (as_source ctx (expression ctx test)) in
              let next = Ir.new_label ctx.ir in
              Ir.terminate ctx.ir (Branch (c, case_label, next));
              Ir.place ctx.ir next ~depth:ctx.depth
          | Never_equal -> ignore (expression ctx test)
          | Compared _ -> refuse "a case of another kind than its integer discriminant" (expression_place test))
      | None -> ())
    cases labels;
  let default = List.fold_left2 (fun found (case : case) l -> match found, case.test with None, None -> Some l | _ -> found) None cases labels in
  Ir.terminate ctx.ir (Jump (match default with Some l -> l | None -> exit_label));
  ctx.loops <- { exit_label; continue_label = None; labels = [] } :: ctx.loops;
  List.iter2 (fun (case : case) l -> place ctx l; List.iter (statement ctx) case.statements) cases labels;
  ctx.loops <- List.tl ctx.loops;
  place ctx exit_label

(* The program's top-level statements as one graph, ending in Exit. *)
let program ~(facts : Program_facts.t) ~(census : Trap_census.census) (statements : statement list) : Ir.graph =
  let ctx = { ir = Ir.create (); facts; census; carried = Constant_bindings.carried_table (); locals = Hashtbl.create 32; loops = []; depth = 0; place = None } in
  Ir.place ctx.ir (Ir.new_label ctx.ir) ~depth:0;
  List.iter (statement ctx) statements;
  Ir.terminate ctx.ir Exit;
  Ir.finished ctx.ir
