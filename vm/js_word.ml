(* JavaScript's 32-bit word (js_word.mli). Every step is a float or Int32
   primitive and word_of is inlined, so ocamlopt keeps the words unboxed. *)

let two_to_32 = 4294967296.0
let two_to_31 = 2147483648.0

let[@inline] word_of (number : float) : int32 =
  if not (Float.is_finite number) then 0l
  else
    (* In (-2^32, 2^32), then moved by 2^32 into [-2^31, 2^31), where the
       conversion is exact on every target. *)
    let whole = Float.trunc (Float.rem number two_to_32) in
    let signed = if whole >= two_to_31 then whole -. two_to_32 else if whole < -.two_to_31 then whole +. two_to_32 else whole in
    Int32.of_float signed

let[@inline] unsigned_of_word (word : int32) : float =
  let signed = Int32.to_float word in
  if signed < 0.0 then signed +. two_to_32 else signed

let[@inline] shift_count (count : float) : int = Int32.to_int (word_of count) land 31

let bit_not x = Int32.to_float (Int32.lognot (word_of x))
let bit_and x y = Int32.to_float (Int32.logand (word_of x) (word_of y))
let bit_or x y = Int32.to_float (Int32.logor (word_of x) (word_of y))
let bit_xor x y = Int32.to_float (Int32.logxor (word_of x) (word_of y))
let shift_left x y = Int32.to_float (Int32.shift_left (word_of x) (shift_count y))
let shift_right x y = Int32.to_float (Int32.shift_right (word_of x) (shift_count y))
let shift_right_unsigned x y = unsigned_of_word (Int32.shift_right_logical (word_of x) (shift_count y))
