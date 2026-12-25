type census = {
  by_offset : (int, Trap.t) Hashtbl.t;
  order : Trap.t list;
  messages : Trap.t -> Trap_texts.messages;
  products : Small_products.t;
  ranges : Range_facts.t;
}

let census_of_traps ~messages ~products ~ranges (traps : Trap.t list) =
  let by_offset = Hashtbl.create 64 in
  List.iter (fun (trap : Trap.t) -> Hashtbl.add by_offset trap.position.offset trap) traps;
  { by_offset; order = traps; messages; products; ranges }

let found census (position : Lexer.source_position) ~is_wanted =
  List.find_opt (fun (trap : Trap.t) -> is_wanted trap.operation) (Hashtbl.find_all census.by_offset position.offset)

let traps_at census (position : Lexer.source_position) = Hashtbl.find_all census.by_offset position.offset

type division_tests = { zero_tested : bool; overflow_tested : bool }

let range_division_tests (integer_type : Kava_integers.integer_type) ~(is_quotient : bool) (divisor : Range_facts.range option) : division_tests =
  let holds n : bool = match divisor with Some r -> r.low <= n && n <= r.high | None -> true in
  { zero_tested = holds 0; overflow_tested = is_quotient && integer_type = I32 && holds (-1) }

let division_tests census (trap : Trap.t) : division_tests =
  let divisor = Range_facts.divisor_range census.ranges trap in
  match trap.operation with
  | Integer_trap ((Remainder | Compound Remainder_assign), integer_type) -> range_division_tests integer_type ~is_quotient:false divisor
  | Integer_trap ((Divided | Floored), integer_type) -> range_division_tests integer_type ~is_quotient:true divisor
  | _ -> failwith "lowering bug: a division's tests asked of a trap that divides nothing"

let is_written census (trap : Trap.t) (operator : Ast.binary_operator option) : bool =
  match trap.operation, operator with
  | Integer_trap (Overflow, integer_type), Some Multiply -> not (Small_products.is_small census.products trap.position integer_type)
  | Integer_trap ((Remainder | Compound Remainder_assign | Divided | Floored), _), _ ->
      let tests = division_tests census trap in
      tests.zero_tested || tests.overflow_tested
  | Integer_trap (Overflow, _), Some (Add | Subtract) | Integer_trap ((Compound _ | Stepped _), _), _ -> not (Range_facts.is_safe census.ranges trap)
  | Integer_trap (Negated, I64), _ -> false
  | _ -> true
