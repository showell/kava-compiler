(* Kava's integer types and their ranges. Roc oracle: KavaTypes' ranges. *)

type integer_type = I32 | I64

type bounds = { low : int; high : int }

let i32_range = { low = -2147483648; high = 2147483647 }

let safe_integer_range = { low = -9007199254740991; high = 9007199254740991 }

let u64_bound_as_float = 18446744073709551616.0

let range = function I32 -> i32_range | I64 -> safe_integer_range
