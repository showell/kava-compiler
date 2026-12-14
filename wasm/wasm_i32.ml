type t = int32

let of_int32 value = value

let write buffer value = Leb.write_signed buffer (Int64.of_int32 value)
