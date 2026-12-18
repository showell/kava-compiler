type outcome = Checked | Kept | Elided

type census = {
  by_offset : (int, Trap.t) Hashtbl.t;
  outcomes : (int * Trap.operation, outcome) Hashtbl.t;
  order : Trap.t list;
  messages : Trap.t -> Trap_texts.messages;
  mutable copying : int;
  copied : (int * Trap.operation, outcome) Hashtbl.t;
  products : Small_products.t;
  ranges : Range_facts.t;
}

let key (trap : Trap.t) = (trap.position.offset, trap.operation)

let census_of_traps ~messages ~products ~ranges (traps : Trap.t list) =
  let by_offset = Hashtbl.create 64 in
  List.iter (fun (trap : Trap.t) -> Hashtbl.add by_offset trap.position.offset trap) traps;
  { by_offset; outcomes = Hashtbl.create 64; order = traps; messages; copying = 0; copied = Hashtbl.create 16; products; ranges }

let found census (position : Lexer.source_position) ~is_wanted =
  List.find_opt (fun (trap : Trap.t) -> is_wanted trap.operation) (Hashtbl.find_all census.by_offset position.offset)

let traps_at census (position : Lexer.source_position) = Hashtbl.find_all census.by_offset position.offset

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

let copy_entered census = census.copying <- census.copying + 1
let copy_left census = census.copying <- census.copying - 1

let kept census trap = recorded census trap Kept

type counts = { traps : int; checked : int; kept : int; elided : int; trap_outcomes : (Trap.t * outcome option) list  }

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
