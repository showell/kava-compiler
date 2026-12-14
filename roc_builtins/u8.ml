(* Roc's U8, 0 to 255, as an OCaml int. Plus and minus crash outside it. *)

type t = int

let in_range what r = if r < 0 || r > 255 then Crash.crash (what ^ ": the answer does not fit in a U8") else r

let plus a b = in_range "U8.plus" (a + b)
let minus a b = in_range "U8.minus" (a - b)
let is_eq (a : t) b = a = b
let is_lt (a : t) b = a < b
let is_lte (a : t) b = a <= b
let is_gt (a : t) b = a > b
let is_gte (a : t) b = a >= b
let to_u32 (a : t) = a
let to_f64 (a : t) = float_of_int a
let div_trunc_by a b = if b = 0 then Crash.crash "U8.div_trunc_by: division by 0" else a / b
let rem_by a b = if b = 0 then Crash.crash "U8.rem_by: remainder by 0" else a mod b
let to_u64 (a : t) = a
