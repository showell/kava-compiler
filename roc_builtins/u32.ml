(* Roc's U32, 0 to 2^32 - 1, as an OCaml int. Plus and times crash outside
   it; division and remainder crash on 0. An int of 32 bits or fewer
   (js_of_ocaml, wasm_of_ocaml) tops out first, at max_int, and an answer
   past it crashes too, never wraps. The VM's 32-bit words are JavaScript's,
   not Roc's: vm/js_word.ml. *)

type t = int

let highest = if Sys.int_size > 32 then (1 lsl 32) - 1 else max_int

let in_range what r = if r < 0 || r > highest then Crash.crash (what ^ ": the answer does not fit in a U32") else r

let plus a b = in_range "U32.plus" (a + b)

let times a b =
  if a <> 0 && b > highest / a then Crash.crash "U32.times: the answer does not fit in a U32" else a * b

let div_trunc_by a b = if b = 0 then Crash.crash "U32.div_trunc_by: division by 0" else a / b
let rem_by a b = if b = 0 then Crash.crash "U32.rem_by: remainder by 0" else a mod b
let to_u8_wrap (a : t) = a land 0xFF

let is_eq (a : t) b = a = b
let is_lt (a : t) b = a < b
let is_lte (a : t) b = a <= b
let is_gt (a : t) b = a > b
let is_gte (a : t) b = a >= b

