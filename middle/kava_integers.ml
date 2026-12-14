(* Kava's integer types and their ranges. Roc oracle: KavaTypes' ranges. *)

type integer_type = I32 | I64

type bounds = { low : float; high : float }

let i32_range = { low = -2147483648.0; high = 2147483647.0 }

let safe_integer_range = { low = -9007199254740991.0; high = 9007199254740991.0 }

let u64_bound_as_float = 18446744073709551616.0

let range = function I32 -> i32_range | I64 -> safe_integer_range
