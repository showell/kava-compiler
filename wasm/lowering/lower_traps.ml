(* Each trap at its operation (the wasm design's W4, 2.2's census): the one
   home of the checks the lowering writes for kava's traps and of the
   census that records each trap's outcome.

   The census: every Trap.t of the program's traps (Kava_program.read's
   program_traps) gets exactly one outcome, by its key (its position's
   offset and its operation). Checked: its check is written at its
   operation, after its operands. Kept: a conversion that keeps its value
   (toNumber, an integer widened or to its own type), which lowers to
   nothing, since its operand is already a wasm value of its proved kind.
   Elided: a check that can't fire, left out: is_written, below, the one
   question every writer of a check asks.
   The design's Moved has no writer yet. A trap met twice, or
   left with no outcome, is the lowering's bug (a Failure); a copy of an
   inlined function meets its traps again, and each copy's outcome must be
   its function's (recorded).

   The checks. Integers are i64 at run time (the design's 3.3) and every
   operand lies inside its type's range, at most 2^53 - 1 in size
   (Kava_integers), so a sum, a difference, a negation and an i32's
   product can't wrap in i64: each is computed, then tested against its
   type's range. An i64's product can wrap (2^32 * 2^32 is 0 in i64), so
   its range is tested on the f64 product: a true product past 2^53 - 1 is
   at least 2^53, a double, and rounding is monotonic, so the f64 product
   is past 2^53 - 1 exactly when the true one is. A remainder, a divTrunc
   and a divFloor test the divisor for 0 first (but a nonzero literal's), then divide, as i32s where
   that gives the same answers and traps (Narrow_division). A toI32 or toI64 of a
   number tests that it is whole and in range, and prints its value. An
   item's read tests its index below its array's length, and a store at
   most at it (a store at the length appends). Each check that fails calls
   the runtime's trap routine with its message (Trap_texts.messages), which
   writes it to file 2 and exits 1. *)

type outcome = Checked | Kept | Elided

type census = {
  by_offset : (int, Trap.t) Hashtbl.t;  (* every trap, by its position's offset *)
  outcomes : (int * Trap.operation, outcome) Hashtbl.t;
  order : Trap.t list;
  messages : Trap.t -> Trap_texts.messages;
  mutable copying : int;  (* how many inlined copies (Inlining) are being lowered around the walk now *)
  copied : (int * Trap.operation, outcome) Hashtbl.t;  (* each trap a copy met, with the outcome its copy wrote *)
  products : Small_products.t;  (* the products their operands bound *)
  ranges : Range_facts.t;  (* the sums, compounds and steps proved inside their types *)
}

let key (trap : Trap.t) = (trap.position.offset, trap.operation)

let census_of_traps ~messages ~products ~ranges (traps : Trap.t list) =
  let by_offset = Hashtbl.create 64 in
  List.iter (fun (trap : Trap.t) -> Hashtbl.add by_offset trap.position.offset trap) traps;
  { by_offset; outcomes = Hashtbl.create 64; order = traps; messages; copying = 0; copied = Hashtbl.create 16; products; ranges }

(* The trap kava proved at [position] whose operation [is_wanted] says;
   None where there is none. Finding records nothing: an outcome is
   recorded only where its check is written (below), so a check found and
   then not written leaves its trap with no outcome. *)
let found census (position : Lexer.source_position) ~is_wanted =
  List.find_opt (fun (trap : Trap.t) -> is_wanted trap.operation) (Hashtbl.find_all census.by_offset position.offset)

(* Every trap kava proved at [position], whatever its operation. *)
let traps_at census (position : Lexer.source_position) = Hashtbl.find_all census.by_offset position.offset

(* A trap's outcome, recorded where its check is written. Inside an
   inlined copy (copying above 0) the callee's traps are met again: each
   copy's outcome goes to [copied], never to the census, and counted
   holds it to the original's. *)
let recorded census (trap : Trap.t) outcome =
  if census.copying > 0 then begin
    (match Hashtbl.find_opt census.copied (key trap) with
     | Some earlier when earlier <> outcome ->
         failwith (Printf.sprintf "lowering bug: copies of the trap at line %d, column %d wrote two outcomes" trap.position.line trap.position.column)
     | _ -> ());
    Hashtbl.replace census.copied (key trap) outcome
  end
  else if Hashtbl.mem census.outcomes (key trap) then
    failwith (Printf.sprintf "lowering bug: a trap at line %d, column %d met twice" trap.position.line trap.position.column)
  else Hashtbl.replace census.outcomes (key trap) outcome

(* Around an inlined copy's body (Lower.inlined_call). *)
let copy_entered census = census.copying <- census.copying + 1
let copy_left census = census.copying <- census.copying - 1

(* A conversion that keeps its value: nothing is written, and it is
   recorded here, where that nothing is. *)
let kept census trap = recorded census trap Kept

(* The census's counts: the program's traps, and how many were checked and
   kept. A trap with neither is a gap the compare shows (recorded below
   traps), never hidden. *)
type counts = { traps : int; checked : int; kept : int; elided : int }

let counted census =
  Hashtbl.iter
    (fun ((offset, _) as k) outcome ->
      if Hashtbl.find_opt census.outcomes k <> Some outcome then
        let line = match Hashtbl.find_opt census.by_offset offset with Some (trap : Trap.t) -> trap.position.line | None -> 0 in
        failwith (Printf.sprintf "lowering bug: an inlined copy of the trap on line %d wrote an outcome its function didn't" line))
    census.copied;
  List.fold_left
    (fun counts (trap : Trap.t) ->
      match Hashtbl.find_opt census.outcomes (key trap) with
      | Some Checked -> { counts with traps = counts.traps + 1; checked = counts.checked + 1 }
      | Some Kept -> { counts with traps = counts.traps + 1; kept = counts.kept + 1 }
      | Some Elided -> { counts with traps = counts.traps + 1; elided = counts.elided + 1 }
      | None -> { counts with traps = counts.traps + 1 })
    { traps = 0; checked = 0; kept = 0; elided = 0 } census.order

(* What a check needs of the function it is written into. *)
type emitter = {
  code : Code.t;
  temporary : Value_type.t -> int;  (* a fresh local *)
  text_address : string -> int;  (* a constant's address *)
  trap_index : unit -> int;  (* the trap routine's function index, marked called *)
}

let add e instruction = Code.add e.code instruction
let numeric e op = add e (Wasm_instr.Numeric op)
let i32_const e n = add e (Wasm_instr.I32_const (Wasm_i32.of_int32 (Int32.of_int n)))
let local_get e n = add e (Wasm_instr.Local_get (Local_index.of_int n))
let local_set e n = add e (Wasm_instr.Local_set (Local_index.of_int n))
let local_tee e n = add e (Wasm_instr.Local_tee (Local_index.of_int n))

(* The trap routine called: its first text, the value (when [value] names
   an f64 local) and the text after it; it doesn't return. *)
let trap_called e ~before ~value ~after =
  i32_const e (e.text_address before);
  i32_const e (String.length before);
  (match value with Some local -> local_get e local | None -> add e (Wasm_instr.F64_const 0.0));
  i32_const e (match value with Some _ -> 1 | None -> 0);
  i32_const e (if after = "" then 0 else e.text_address after);
  i32_const e (String.length after);
  add e (Wasm_instr.Call (Func_index.of_int (e.trap_index ())));
  add e Wasm_instr.Unreachable

(* Under the i32 on the stack: when true, the trap. *)
let trapped_when e message =
  let label = Code.if_ e.code Block_type.Empty in
  trap_called e ~before:message ~value:None ~after:"";
  Code.end_ e.code label

(* What Narrow_division needs of [e]. *)
let division_writer e : Narrow_division.writer = { code = e.code; temporary = e.temporary; trapped_when = trapped_when e }

let bounds (integer_type : Kava_integers.integer_type) =
  let range = Kava_integers.range integer_type in
  (Int64.of_float range.low, Int64.of_float range.high)

let overflow_text census trap =
  match census.messages trap with
  | Trap_texts.Overflow_message text -> text
  | _ -> failwith "lowering bug: an overflow trap with no overflow message"

(* The i64 on the stack tested against [integer_type]'s range, and left;
   past it, the trap printing [message]. One unsigned compare, as Roc
   writes it: x - low (wrapping) >u high - low. Exact for every i64 x:
   subtracting low is a bijection of the i64s mod 2^64 that maps [low,
   high] onto [0, high - low], so everything else lands above it, as an
   unsigned number. For an i64, (x + (2^53 - 1)) >u (2^54 - 2). *)
let range_checked_with e message integer_type =
  let low, high = bounds integer_type in
  let x = e.temporary Value_type.I64 in
  local_tee e x;
  add e (Wasm_instr.I64_const (Int64.neg low));
  numeric e Numeric_op.I64_add;
  add e (Wasm_instr.I64_const (Int64.sub high low));
  numeric e Numeric_op.I64_gt_u;
  trapped_when e message;
  local_get e x

let range_checked e census trap integer_type = range_checked_with e (overflow_text census trap) integer_type

let trap_integer_type (trap : Trap.t) =
  match trap.operation with
  | Integer_trap (_, integer_type) -> integer_type
  | _ -> failwith "lowering bug: an integer check on a trap of no integer type"

(* A division trap's operation and its zero message: a `%`'s or a `%=`'s
   remainder, a divTrunc's or a divFloor's quotient. *)
let division census (trap : Trap.t) =
  match trap.operation, census.messages trap with
  | Integer_trap ((Remainder | Compound Remainder_assign), _), Trap_texts.Remainder_messages { zero } -> (Narrow_division.Remainder, zero)
  | Integer_trap (((Divided | Floored) as operation), _), Trap_texts.Division_messages { overflow; zero } ->
      (Narrow_division.Quotient { floored = (operation = Floored); overflow }, zero)
  | _ -> failwith "lowering bug: a division trap with no division messages"

(* A division trap's tests (Narrow_division.planned, the one decision),
   from its divisor's range. *)
let division_plan census (trap : Trap.t) ~constant_divisor =
  let operation, _ = division census trap in
  Narrow_division.planned (trap_integer_type trap) operation ~divisor:(Range_facts.divisor_range census.ranges trap) ~constant_divisor

(* The instructions of the division of the two i64s on the stack, by
   [trap]'s plan, from Narrow_division: written only; its caller records
   the outcome (divided_recorded, binary_checked, elided). *)
let division_instructions e census (trap : Trap.t) ~constant_divisor =
  let operation, zero = division census trap in
  Narrow_division.divided (division_writer e) operation (trap_integer_type trap) (division_plan census trap ~constant_divisor) ~zero

(* `a op b` of two i64s on the stack, checked by [trap]: `+`, `-`, `*`, `%`
   and their compound assignments. *)
let binary_checked ~constant_divisor e census (trap : Trap.t) (operator : Ast.binary_operator) =
  recorded census trap Checked;
  let integer_type = trap_integer_type trap in
  match operator, integer_type with
  | (Add | Subtract), _ ->
      numeric e (if operator = Add then Numeric_op.I64_add else Numeric_op.I64_sub);
      range_checked e census trap integer_type
  | Multiply, I32 -> numeric e Numeric_op.I64_mul; range_checked e census trap integer_type
  | Multiply, I64 ->
      let b = e.temporary Value_type.I64 and a = e.temporary Value_type.I64 in
      local_set e b;
      local_set e a;
      (* The f64 product's size against 2^53 - 1 (the header says why it is exact). *)
      local_get e a; numeric e Numeric_op.F64_convert_i64_s;
      local_get e b; numeric e Numeric_op.F64_convert_i64_s;
      numeric e Numeric_op.F64_mul;
      numeric e Numeric_op.F64_abs;
      add e (Wasm_instr.F64_const Kava_integers.safe_integer_range.high);
      numeric e Numeric_op.F64_gt;
      trapped_when e (overflow_text census trap);
      local_get e a; local_get e b; numeric e Numeric_op.I64_mul
  | Remainder, _ -> division_instructions e census trap ~constant_divisor
  | _ -> failwith "lowering bug: a checked operator with no check"

(* Whether [trap]'s check is written where it is met, at the binary
   [operator] (None: a negation, a step, a conversion, an item): false only
   for a check that can't fire, which is left out and recorded Elided: a
   product its operands bound inside its trap's type (Small_products); a
   sum, a difference, a compound `+=` or `-=` or a step proved inside it
   (Range_facts); a division whose plan writes no test
   (Narrow_division.planned: a nonzero literal divisor, and for an i32's
   quotient one that isn't -1). The one home of that answer: Lower.binary_applied writes
   by it and If_conversion reads it, so an elision added here reaches both. *)
let is_written census (trap : Trap.t) (operator : Ast.binary_operator option) : bool =
  match trap.operation, operator with
  | Integer_trap (Overflow, integer_type), Some Multiply -> not (Small_products.is_small census.products trap.position integer_type)
  | Integer_trap ((Remainder | Compound Remainder_assign | Divided | Floored), _), _ ->
      (* The tests read the tree's fact alone, never the context. *)
      let plan = division_plan census trap ~constant_divisor:false in
      plan.zero_tested || plan.overflow_tested
  | Integer_trap (Overflow, _), Some (Add | Subtract) | Integer_trap ((Compound _ | Stepped _), _), _ -> not (Range_facts.is_safe census.ranges trap)
  | _ -> true

(* `a op b` of the two i64s on the stack, whose trap's check is not written (is_written): the plain
   instruction, its trap recorded Elided, since no check could fire. *)
let elided ~constant_divisor e census trap (operator : Ast.binary_operator) =
  recorded census trap Elided;
  if operator = Remainder then division_instructions e census trap ~constant_divisor
  else
  numeric e
    (match operator with
     | Add -> Numeric_op.I64_add
     | Subtract -> Numeric_op.I64_sub
     | Multiply -> Numeric_op.I64_mul
     | _ -> failwith "lowering bug: an elided check of an operator with no plain instruction")

(* `-x` of the i64 on the stack, checked. *)
let negated_checked e census trap =
  recorded census trap Checked;
  let x = e.temporary Value_type.I64 in
  local_set e x;
  add e (Wasm_instr.I64_const 0L);
  local_get e x;
  numeric e Numeric_op.I64_sub;
  range_checked e census trap (trap_integer_type trap)

(* divTrunc(a, b) or divFloor(a, b) of the two i64s on the stack, by
   [trap], left as an i64: written by Narrow_division, the one home of the
   division's instructions (its zero test, an i32's overflow, the i32
   path), with the tests its plan names; recorded Checked, or Elided when
   it writes none (is_written): recorded, then written. *)
let divided_recorded e census (trap : Trap.t) ~constant_divisor =
  recorded census trap (if is_written census trap None then Checked else Elided);
  division_instructions e census trap ~constant_divisor

(* A `%` Wrapped_remainders keeps as a counter: its zero test as the
   division would write it ([divisor] pushes n; n == 0 traps with the
   `%`'s message), recorded Checked, or Elided where its plan writes no
   test, as is_written answers for the `%` itself; then the counter's
   local, which holds the remainder. *)
let wrapped_remainder e census (trap : Trap.t) ~divisor ~counter =
  if is_written census trap (Some Ast.Remainder) then begin
    recorded census trap Checked;
    let _, zero = division census trap in
    divisor ();
    numeric e Numeric_op.I64_eqz;
    trapped_when e zero
  end
  else recorded census trap Elided;
  local_get e counter

(* toI32 or toI64 of the f64 on the stack: whole and in range, else the
   trap with its value; left as an i64. *)
let converted_checked e census trap =
  recorded census trap Checked;
  let before, after = match census.messages trap with
    | Trap_texts.Conversion_message { before; after } -> (before, after)
    | _ -> failwith "lowering bug: a conversion trap with no conversion message"
  in
  let low, high = bounds (trap_integer_type trap) in
  let x = e.temporary Value_type.F64 in
  local_tee e x;
  local_get e x;
  numeric e Numeric_op.F64_trunc;
  numeric e Numeric_op.F64_ne;
  local_get e x;
  add e (Wasm_instr.F64_const (Int64.to_float low));
  numeric e Numeric_op.F64_lt;
  numeric e Numeric_op.I32_or;
  local_get e x;
  add e (Wasm_instr.F64_const (Int64.to_float high));
  numeric e Numeric_op.F64_gt;
  numeric e Numeric_op.I32_or;
  let label = Code.if_ e.code Block_type.Empty in
  trap_called e ~before ~value:(Some x) ~after;
  Code.end_ e.code label;
  local_get e x;
  numeric e Numeric_op.I64_trunc_f64_s

(* Math.abs of the i64 on the stack (already made its absolute value),
   checked by [trap] against its type's range: only an i32's -2^31 leaves
   it. Leaves the value. *)
let absolute_checked e census trap =
  recorded census trap Checked;
  range_checked e census trap (trap_integer_type trap)

(* wrapI32's trap, which can't fire on a value of its proved kind
   (Trap_texts' Silent): Kept, as a conversion that keeps its value is,
   since Checked means a check that can fire. Recorded where the wrap is
   written (Lower's wrapI32). *)
let wrapped census trap = recorded census trap Kept

(* An item's read or store, checked by [trap]: the i64 index in local
   [index] against the length of the array whose boxed value is in local
   [array], the record's first word. Compared unsigned, so a negative index
   is past every length: a read's index must be below the length, a
   store's at most at it. kava proves the index an integer, so no fraction
   reaches here. Leaves nothing. *)
let item_checked e census (trap : Trap.t) ~array ~index =
  recorded census trap Checked;
  let message = match census.messages trap with
    | Trap_texts.Outside_message text -> text
    | _ -> failwith "lowering bug: an item trap with no outside message"
  in
  local_get e index;
  local_get e array;
  numeric e Numeric_op.I32_wrap_i64;
  add e (Wasm_instr.Load (Memory_access.load Memory_access.I64_load ~align:3 ~offset:Memory_layout.record_length_offset));
  (match trap.operation with
   | Item_trap Indexed -> numeric e Numeric_op.I64_ge_u
   | Item_trap Stored -> numeric e Numeric_op.I64_gt_u
   | _ -> failwith "lowering bug: an item check on a trap of no item read or store");
  trapped_when e message

(* The positions in the code of what item_read_guarded wrote: the whole
   read from [start] to [stop], and in it the cold trap call from
   [cold_start] (its if) to [cold_stop] (past its end) and the item's
   address, its caller's, from [address_start] to [address_stop].
   If_conversion exempts the read's own instructions from its scan and
   scans the address's. *)
type guarded_read = { start : int; stop : int; cold_start : int; cold_stop : int; address_start : int; address_stop : int }

(* A boolean item's read under the i32 guard in local [guard] (If_conversion's
   Guarded_read, `g && a[i]`): the item check of [trap], as item_checked
   writes it but and-ed with the guard, so it fires exactly when the branch
   form's would (the guard true, the index outside); then the item's
   address, [address] writes it, redirected to address 0 when the guard is
   false (memory's first byte, always there), and [load]. The caller masks
   the value with the guard. Leaves the loaded i32. *)
let item_read_guarded e census (trap : Trap.t) ~guard ~array ~index ~address ~load =
  recorded census trap Checked;
  let message = match census.messages trap, trap.operation with
    | Trap_texts.Outside_message text, Item_trap Indexed -> text
    | _ -> failwith "lowering bug: a guarded read on a trap of no item read"
  in
  let start = Code.length e.code in
  local_get e guard;
  local_get e index;
  local_get e array;
  numeric e Numeric_op.I32_wrap_i64;
  add e (Wasm_instr.Load (Memory_access.load Memory_access.I64_load ~align:3 ~offset:Memory_layout.record_length_offset));
  numeric e Numeric_op.I64_ge_u;
  numeric e Numeric_op.I32_and;
  let cold_start = Code.length e.code in
  trapped_when e message;
  let cold_stop = Code.length e.code in
  let address_start = Code.length e.code in
  address ();
  let address_stop = Code.length e.code in
  i32_const e 0;
  local_get e guard;
  add e Wasm_instr.Select;
  add e (Wasm_instr.Load load);
  let stop = Code.length e.code in
  { start; stop; cold_start; cold_stop; address_start; address_stop }

(* A Map's `get`, checked by [trap]: the entry's address in the i32 local
   [found] (Maps_runtime's find), 0 when the Map doesn't hold the key, which
   traps. Leaves nothing. *)
let missing_checked e census (trap : Trap.t) ~found =
  recorded census trap Checked;
  let message = match census.messages trap with
    | Trap_texts.Missing_message text -> text
    | _ -> failwith "lowering bug: a Map's get trap with no missing message"
  in
  local_get e found;
  numeric e Numeric_op.I32_eqz;
  trapped_when e message

(* Which kinds the lowering checks, the one allow-list Lower_refusals reads:
   any other trap refuses its program. *)
let is_lowered (operation : Trap.operation) : bool =
  match operation with
  | Kept _ -> true
  | Integer_trap ((Overflow | Remainder | Negated | Compound _ | Stepped _ | Converted | Divided | Floored | Wrapped | Absolute), _) -> true
  | Item_trap (Indexed | Stored | Missing) -> true
  | Integer_trap (Powered, _) -> false
