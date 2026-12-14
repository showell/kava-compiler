type t = Int64.t

let write buffer value = Leb.write_signed buffer value
