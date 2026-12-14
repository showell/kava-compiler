(* Kava's integer types and their ranges: the one home of every integer
   limit the middle knows. Roc oracle: KavaTypes' safe_integer_range,
   i32_range and integer_range (kava/roc/KavaTypes.roc). Every range here
   lies inside ±(2^53 - 1), so an OCaml int holds it on every target. *)

type integer_type = I32 | I64

(* The least and the greatest value of a range, both included. *)
type bounds = private { low : int; high : int }

(* An i32's range, -2^31 to 2^31 - 1. *)
val i32_range : bounds

(* An i64's range: every safe integer, ±(2^53 - 1), the whole numbers a
   double holds exactly with both neighbours. *)
val safe_integer_range : bounds

(* An integer type's range. *)
val range_of : integer_type -> bounds
