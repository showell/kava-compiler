exception Crash of string

let crash reason = raise (Crash reason)

let past_63_bits what = crash (what ^ ": past " ^ string_of_int Sys.int_size ^ " bits: not supported by the port yet")

let unsupported what = crash (what ^ ": not supported by the port yet")
