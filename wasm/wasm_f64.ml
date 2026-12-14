type t = float

let write buffer value = Buffer.add_int64_le buffer (Int64.bits_of_float value)
