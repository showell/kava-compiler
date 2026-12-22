open Ir

let name = "rt.to_i32_wrapped"

let large_exponent = 1086
let exponent_bias_and_bits = 1075
let hidden_bit = 0x10000000000000L
let fraction_mask = 0xFFFFFFFFFFFFFL

let graph () : Ir.graph =
  let t = Ir.create () in
  let depth = 0 in
  let label () = Ir.new_label t in
  let place l = Ir.place t l ~depth in
  let imm n = Immediate (Int32.of_int n) in
  place (label ());
  let x = match Ir.parameter t Double_class 0 with Double_register x -> x | _ -> failwith "x86 bug: to_i32_wrapped's parameter" in
  let result = Ir.integer_variable t in
  let finished = label () in
  let ended () = Ir.terminate t (Jump finished) in
  let bits = Ir.double_bits t x in
  let biased = Ir.word_bitwise t Word_and (Ir.word_bitwise t Word_shift_right bits (imm 52)) (imm 0x7FF) in
  let truncates = label () and large = label () in
  Ir.terminate t (Branch (Ir.compare t Less biased (imm large_exponent), truncates, large));
  place truncates;
  Ir.move t result (Ir.low_word t (Ir.integer_of_double t x));
  ended ();
  place large;
  let shift = Ir.arithmetic t Subtract biased (imm exponent_bias_and_bits) in
  let shifted = label () and gone = label () in
  Ir.terminate t (Branch (Ir.compare t Less shift (imm 32), shifted, gone));
  place gone;
  ignore (Ir.constant ~into:result t 0L);
  ended ();
  place shifted;
  let fraction = Ir.word_bitwise t Word_and bits (Register (Ir.constant t fraction_mask)) in
  let whole = Ir.word_bitwise t Word_or fraction (Register (Ir.constant t hidden_bit)) in
  let low = Ir.low_word t (Ir.word_bitwise t Word_shift_left whole (Register shift)) in
  let negative = label () and positive = label () in
  Ir.terminate t (Branch (Ir.compare t Less bits (imm 0), negative, positive));
  place negative;
  Ir.move t result (Ir.low_word t (Ir.negated t low));
  ended ();
  place positive;
  Ir.move t result low;
  ended ();
  place finished;
  Ir.terminate t (Return (Some (Integer_register result)));
  Ir.finished t
