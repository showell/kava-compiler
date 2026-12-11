(* Roc's U64 as an OCaml int. Minus crashes below 0, as in Roc. Roc's top
   (2^64 - 1) lies past OCaml's 63 bits, so a sum that passes max_int is
   refused (Crash.past_63_bits), never wrapped. *)

type t = int

let plus a b =
  let r = a + b in
  if r < 0 then Crash.past_63_bits "U64.plus" else r

let minus a b = if b > a then Crash.crash "U64.minus: the answer is below 0" else a - b
let min (a : t) b = if a < b then a else b

(* `//`: the quotient toward zero (for an unsigned one, the floor); a zero
   divisor crashes, as Roc's does. *)
let div_trunc_by a b = if b = 0 then Crash.crash "U64.div_trunc_by: division by zero" else a / b
let minus_saturated a b = if b > a then 0 else a - b

(* Every U64 the port holds is below 2^62, so its bits read as an I64 are the
   same number. *)
let to_i64_wrap (a : t) = a

let is_eq (a : t) b = a = b
let is_lt (a : t) b = a < b
let is_lte (a : t) b = a <= b
let is_gt (a : t) b = a > b
let is_gte (a : t) b = a >= b

let to_str (a : t) = string_of_int a

(* Checked, as plus is: an answer past 63 bits is refused, never wrapped. *)
let times a b = if a <> 0 && b > max_int / a then Crash.past_63_bits "U64.times" else a * b

let max (a : t) b = if a > b then a else b

(* Exact below 2^53, rounded to the nearest double above, as Roc's is. *)
let to_f64 (a : t) = float_of_int a

(* Roc's U64.until: the numbers from [a] up to but not [b], as an iterator
   (Rlist.from_iter). *)
let until (a : t) (b : t) : t Seq.t = Seq.init (if b > a then b - a else 0) (fun i -> a + i)
