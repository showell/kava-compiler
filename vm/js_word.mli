(* JavaScript's 32-bit word: the one home of the bitwise operators' numbers
   (ECMAScript's ToInt32 and ToUint32, and `~ & | ^ << >> >>>`). The word is
   an Int32, so it holds the same bits under js_of_ocaml (32-bit int) and
   wasm_of_ocaml (31-bit int) as natively. Each operator takes and gives a
   double, so no word crosses a module and none is boxed. *)

(* ToInt32: NaN and the infinities are 0; any other double is truncated
   toward zero and taken modulo 2^32, as the signed word with those bits
   (4294967295 is -1, -1 is -1, 2^32 + 5 is 5). *)
val word_of : float -> int32

(* The word read as unsigned (ToUint32's value): -1l is 4294967295. *)
val unsigned_of_word : int32 -> float

(* `~x`. *)
val bit_not : float -> float

(* `x & y`, `x | y`, `x ^ y`. *)
val bit_and : float -> float -> float

val bit_or : float -> float -> float

val bit_xor : float -> float -> float

(* `x << y`, `x >> y` (the sign fills) and `x >>> y` (zeros fill; the
   answer unsigned): the count is ToUint32 of [y] modulo 32. *)
val shift_left : float -> float -> float

val shift_right : float -> float -> float

val shift_right_unsigned : float -> float -> float
