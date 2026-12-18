(* wasm's budget for if-conversion (lowering_facts' If_conversion decides
   which parts are safe to convert; this module, whether they pay on wasm):
   [budget], the kinds whose truth is light, and [span_checked], which reads the
   span Lower wrote for them. Any instruction that could trap, call, touch
   memory or branch there is kava's bug, stopped loudly (the tree's rule
   and the lowering disagree); past [most_instructions] the parts are too
   costly to run on every path, and Lower writes the branch form instead,
   with the same span. A guarded read (If_conversion's header) runs through
   Lower_traps.item_read_guarded; span_checked exempts exactly the
   emitter's span from its scan, and counts its hot instructions, not its
   cold trap call, against [most_guarded_instructions]. *)

(* wasm's budget for If_conversion's light parts: a number's truth takes
   a local and five instructions (Lower.truth), always past
   [most_instructions], so only a boolean's `!` and an integer's are light.
   It is refused here, before writing, not by span_checked after: the
   local Lower.truth takes is not given back when the span is rewound, so
   leaving it to the measure would leave a dead local in the module. *)
let budget : If_conversion.budget =
  { light_truths = (function Value_kind.Boolean | Integer -> true | Number | Text | Array _ | Object _ | Map _ | Set _ -> false); guarded_reads = true }

(* The most instructions the light parts of one converted expression may
   run on every path: measured against fib's carry (two literals, 2) and
   nibble's `run === 0` (3), with room for one more operation each. *)
let most_instructions = 6

(* The most hot instructions one guarded read runs on every path, its
   receiver and key included: measured against squares' two reads
   (study-squares v_bl2safe), each of which writes exactly this many (a
   local array and a local index: 2 + 2 for them, 7 for the guarded check,
   6 for the item's address, 4 for the redirect and the load). *)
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

(* Of an item's address: anything is_forbidden refuses but a load (today
   the items' address, read from the array's record). *)
let is_forbidden_in_address (instruction : Wasm_instr.t) : bool =
  match instruction with Load _ -> false | _ -> is_forbidden instruction

(* The verdict on what Lower wrote for the light parts, from the code's
   position [at]; a forbidden instruction there is kava's bug (the header).
   With [guarded], the positions Lower_traps.item_read_guarded reported:
   they must be in order and inside the span (so the exemption covers only
   what the emitter wrote, between the positions it took as it wrote). The
   read's own instructions are exempt from the scan; the item's address in
   it, Lower's, is scanned with only a load allowed; the cold trap call is
   left out of the count. *)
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
