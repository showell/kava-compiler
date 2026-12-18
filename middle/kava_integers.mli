type integer_type = I32 | I64

type bounds = private { low : float; high : float }

val i32_range : bounds

val safe_integer_range : bounds

val u64_bound_as_float : float

val range : integer_type -> bounds
