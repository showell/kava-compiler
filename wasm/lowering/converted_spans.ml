let budget : If_conversion.budget =
  { light_truths = (function Value_kind.Boolean | Integer -> true | Number | Text | Array _ | Object _ | Map _ | Set _ -> false); guarded_reads = true }

let most_instructions = 6

let most_guarded_instructions = 21

type span_verdict = Converted | Too_costly

let is_forbidden (instruction : Wasm_instr.t) : bool =
  match instruction with
  | Unreachable | Block _ | Loop _ | If _ | Else | End | Br _ | Br_if _ | Br_table _ | Return | Call _ | Call_indirect _
  | Global_set _ | Load _ | Store _ | Memory_size | Memory_grow | Memory_copy ->
      true
  | Numeric
      ( I32_div_s | I32_div_u | I32_rem_s | I32_rem_u | I64_div_s | I64_div_u | I64_rem_s | I64_rem_u
      | I32_trunc_f64_s | I32_trunc_f64_u | I64_trunc_f64_s | I64_trunc_f64_u ) ->
      true
  | _ -> false

let is_forbidden_in_address (instruction : Wasm_instr.t) : bool =
  match instruction with Load _ -> false | _ -> is_forbidden instruction

let span_checked ?(guarded : Lower_traps.guarded_read option) ~at (span : Wasm_instr.t array) =
  let length = Array.length span in
  (match guarded with
   | Some g ->
       if not (at <= g.start && g.start <= g.cold_start && g.cold_start <= g.cold_stop && g.cold_stop <= g.address_start
               && g.address_start <= g.address_stop && g.address_stop <= g.stop && g.stop <= at + length)
       then failwith "kava bug: If_conversion: the guarded read's positions are out of order or outside the span"
   | None -> ());
  let forbidden i =
    let p = i + at in
    match guarded with
    | Some g when p >= g.address_start && p < g.address_stop -> is_forbidden_in_address
    | Some g when p >= g.start && p < g.stop -> fun _ -> false
    | _ -> is_forbidden
  in
  Array.iteri
    (fun i instruction ->
      if forbidden i instruction then failwith "kava bug: If_conversion: a light part lowered to an instruction that can trap, call, touch memory or branch")
    span;
  match guarded with
  | None -> if length > most_instructions then Too_costly else Converted
  | Some g -> if length - (g.cold_stop - g.cold_start) > most_guarded_instructions then Too_costly else Converted
