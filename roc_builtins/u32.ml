(* Roc's U32, 0 to 2^32 - 1, as an OCaml int. Plus and times crash outside
   it; division and remainder crash on 0. *)

type t = int

let highest = 0xFFFF_FFFF

let in_range what r = if r < 0 || r > highest then Crash.crash (what ^ ": the answer does not fit in a U32") else r

let plus a b = in_range "U32.plus" (a + b)

let times a b =
  if a <> 0 && b > highest / a then Crash.crash "U32.times: the answer does not fit in a U32" else a * b

let div_trunc_by a b = if b = 0 then Crash.crash "U32.div_trunc_by: division by 0" else a / b
let rem_by a b = if b = 0 then Crash.crash "U32.rem_by: remainder by 0" else a mod b
let to_u8_wrap (a : t) = a land 0xFF

(* The same 32 bits read as an I32 (roc_builtins/i32.ml): 2^31 and up count down
   from -2^31 (Builtin.roc: 3000000000 is -1294967296). *)
let to_i32_wrap (a : t) = if a > 0x7FFF_FFFF then a - 0x1_0000_0000 else a

let bitwise_and (a : t) b = a land b
let bitwise_or (a : t) b = a lor b
let bitwise_xor (a : t) b = a lxor b
let bitwise_not (a : t) = a lxor highest

(* Shifts take their count modulo 32, as Roc's `_wrap` shifts do
   (Builtin.roc: shl_wrap(1, 32) is 1); bits shifted past 32 are lost, and
   a right shift fills with zeros. *)
let shl_wrap (a : t) (count : int) = (a lsl (count land 31)) land highest
let shr_zf_wrap (a : t) (count : int) = a lsr (count land 31)
let is_eq (a : t) b = a = b
let is_lt (a : t) b = a < b
let is_lte (a : t) b = a <= b
let is_gt (a : t) b = a > b
let is_gte (a : t) b = a >= b

let to_f64 (a : t) = float_of_int a
