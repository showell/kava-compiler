(* The trap census (the wasm design's W4, 2.2): every Trap.t of the
   program's traps (Kava_program.read's program_traps) gets exactly one
   outcome from the backend that lowers it, by its key (its position's
   offset and its operation), and the one question of which checks are
   written at all (is_written). Moved out of wasm's Lower_traps (the x86
   design's X0, M5), which keeps the checks' instructions: the census and
   its decisions are the same for every backend, so two backends' censuses
   of one program are equal.

   Checked: its check is written at its operation, after its operands.
   Kept: a conversion that keeps its value (toNumber, an integer widened or
   to its own type), which lowers to nothing, since its operand already is
   a value of its proved kind. Elided: a check that can't fire, left out
   (is_written, below, the one question every writer of a check asks).
   The design's Moved has no writer yet. A trap met twice, or left with no
   outcome, is the lowering's bug (a Failure); a copy of an inlined
   function meets its traps again, and each copy's outcome must be its
   function's (recorded). *)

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
type counts = { traps : int; checked : int; kept : int; elided : int; trap_outcomes : (Trap.t * outcome option) list  (* each trap's, in the census's order *) }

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
    { traps = 0; checked = 0; kept = 0; elided = 0; trap_outcomes = Long_lists.map (fun (trap : Trap.t) -> (trap, Hashtbl.find_opt census.outcomes (key trap))) census.order }
    census.order

let trap_integer_type (trap : Trap.t) =
  match trap.operation with
  | Integer_trap (_, integer_type) -> integer_type
  | _ -> failwith "lowering bug: an integer check on a trap of no integer type"

(* Which of a division's tests can fire, from its divisor's range [divisor]
   (None: any value of its type), the one home of that rule: the divisor's
   zero test when the range holds 0, and an i32 quotient's overflow test
   (-2^31 / -1) when it holds -1. An i64's range is symmetric, so its
   quotient never overflows (LANGUAGE.md 2.3). wasm's Narrow_division
   plans its instructions on these tests. *)
type division_tests = { zero_tested : bool; overflow_tested : bool }

let range_division_tests (integer_type : Kava_integers.integer_type) ~(is_quotient : bool) (divisor : Range_facts.range option) : division_tests =
  let holds n : bool = match divisor with Some r -> r.low <= n && n <= r.high | None -> true in
  { zero_tested = holds 0; overflow_tested = is_quotient && integer_type = I32 && holds (-1) }

(* A division trap's tests: a `%`'s or a `%=`'s remainder, a divTrunc's
   or a divFloor's quotient. The tests read the tree's fact alone (the
   divisor's range), never the context, so they are the census's. *)
let division_tests census (trap : Trap.t) : division_tests =
  let divisor = Range_facts.divisor_range census.ranges trap in
  match trap.operation with
  | Integer_trap ((Remainder | Compound Remainder_assign), integer_type) -> range_division_tests integer_type ~is_quotient:false divisor
  | Integer_trap ((Divided | Floored), integer_type) -> range_division_tests integer_type ~is_quotient:true divisor
  | _ -> failwith "lowering bug: a division's tests asked of a trap that divides nothing"

(* Whether [trap]'s check is written where it is met, at the binary
   [operator] (None: a negation, a step, a conversion, an item): false only
   for a check that can't fire, which is left out and recorded Elided: a
   product its operands bound inside its trap's type (Small_products); a
   sum, a difference, a compound `+=` or `-=` or a step proved inside it
   (Range_facts); a division whose tests are both left out
   (division_tests: a nonzero literal divisor, and for an i32's quotient
   one that isn't -1); an i64's negation, which never overflows (its range
   is symmetric, ±(2^53 - 1): LANGUAGE.md 2.3), while an i32's can
   (-(-2^31)). The one home of that answer, for every backend:
   wasm's Lower.binary_applied writes by it and If_conversion reads it, so
   an elision added here reaches both. *)
let is_written census (trap : Trap.t) (operator : Ast.binary_operator option) : bool =
  match trap.operation, operator with
  | Integer_trap (Overflow, integer_type), Some Multiply -> not (Small_products.is_small census.products trap.position integer_type)
  | Integer_trap ((Remainder | Compound Remainder_assign | Divided | Floored), _), _ ->
      (* The tests read the tree's fact alone, never the context. *)
      let tests = division_tests census trap in
      tests.zero_tested || tests.overflow_tested
  | Integer_trap (Overflow, _), Some (Add | Subtract) | Integer_trap ((Compound _ | Stepped _), _), _ -> not (Range_facts.is_safe census.ranges trap)
  | Integer_trap (Negated, I64), _ -> false
  | _ -> true
