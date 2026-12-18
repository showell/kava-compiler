let float_past_max = Float.ldexp 1.0 (Sys.int_size - 1)

let holds (x : float) = x >= -.float_past_max && x < float_past_max
