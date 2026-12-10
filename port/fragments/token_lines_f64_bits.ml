(* TokenLines.f64_bits by hand: an F64's 64 bits as 16 lowercase hex
   digits. The Roc reads them as a U64 (F64.to_bits), which passes the
   port's 63-bit ints for any number from 2 up. *)
let f64_bits (value : float) : Rstr.t = Printf.sprintf "%016Lx" (Int64.bits_of_float value)