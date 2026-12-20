open Ir

let name = "rt.number_value_of_text"
let stop_name = "rt.number_stop"

let digits_most = 15
let exact_power_most = 22
let exponent_digits_most = 4
let text_length_word = 1
let text_bytes_offset = 16
let ascii_end = 128
let canonical_nan = 0x7FF8000000000000L

let graph () : Ir.graph =
  let t = Ir.create () in
  let label () = Ir.new_label t in
  let place ?(depth = 0) l = Ir.place t l ~depth in
  let jump l = Ir.terminate t (Jump l) in
  let branch c yes no = Ir.terminate t (Branch (c, yes, no)) in
  let imm n = Immediate (Int32.of_int n) in
  let reg r = Register r in
  let code c = imm (Char.code c) in
  let variable n = Ir.constant t (Int64.of_int n) in
  let set v x = Ir.move t v x in
  let set_constant v n = ignore (Ir.constant ~into:v t (Int64.of_int n)) in
  let step v n = ignore (Ir.arithmetic ~into:v t Add v (imm n)) in
  let compare c a b = Ir.compare t c a b in
  let integer_value (r : register) = match r with Integer_register i -> i | _ -> failwith "x86 bug: the text reader's byte" in
  place (label ());
  let s = match Ir.parameter t Reference_class 0 with Reference_register s -> s | _ -> failwith "x86 bug: the text reader's parameter" in
  let address = Ir.word_of_reference t s in
  let last = Ir.integer_variable t in
  set last (integer_value (Ir.item_load t Integer_class address (variable text_length_word) Word));
  let bytes = Ir.arithmetic t Add address (imm text_bytes_offset) in
  let byte_at k = integer_value (Ir.item_load t Integer_class bytes k Byte) in
  let at = variable 0 in
  let result = Ir.double_variable t in
  let finished = label () and nan_given = label () and stopped = label () in
  let space_test c = Ir.boolean_or t (compare Equal c (code ' ')) (compare Below (Ir.arithmetic t Subtract c (code '\t')) (imm 5)) in
  let edge_scanned ~more ~byte ~past ~done_ =
    let test = label () and look = label () and space = label () and other = label () in
    jump test;
    place ~depth:1 test;
    branch (more ()) look done_;
    place ~depth:1 look;
    let c = byte () in
    branch (space_test c) space other;
    place ~depth:1 space;
    past ();
    jump test;
    place ~depth:1 other;
    branch (compare Above_or_equal c (imm ascii_end)) stopped done_
  in
  let lead_done = label () in
  edge_scanned ~more:(fun () -> compare Less at (reg last)) ~byte:(fun () -> byte_at at) ~past:(fun () -> step at 1) ~done_:lead_done;
  place lead_done;
  let trail_done = label () in
  edge_scanned ~more:(fun () -> compare Less at (reg last)) ~byte:(fun () -> byte_at (Ir.arithmetic t Subtract last (imm 1))) ~past:(fun () -> step last (-1)) ~done_:trail_done;
  place trail_done;
  let empty = label () and some = label () in
  branch (compare Equal at (reg last)) empty some;
  place empty;
  Ir.double_move t result (Ir.double_constant t 0.0);
  jump finished;
  place some;
  let negative = variable 0 in
  let unsigned_at = Ir.integer_variable t in
  set unsigned_at at;
  let first = byte_at at in
  let minus = label () and other_sign = label () and plus = label () and signed = label () in
  branch (compare Equal first (code '-')) minus other_sign;
  place minus;
  set_constant negative 1;
  step at 1;
  jump signed;
  place other_sign;
  branch (compare Equal first (code '+')) plus signed;
  place plus;
  step at 1;
  jump signed;
  place signed;
  let signed_result d =
    let flip = label () and keep = label () in
    branch (compare Equal negative (imm 1)) flip keep;
    place flip;
    Ir.double_move t result (Ir.double_negated t d);
    jump finished;
    place keep;
    Ir.double_move t result d;
    jump finished
  in
  let word = "Infinity" in
  let infinity_missed = label () and infinity = label () in
  let sized = label () in
  branch (compare Equal (Ir.arithmetic t Subtract last (reg at)) (imm (String.length word))) sized infinity_missed;
  place sized;
  String.iteri
    (fun k c ->
      let next = if k = String.length word - 1 then infinity else label () in
      branch (compare Equal (byte_at (Ir.arithmetic t Add at (imm k))) (code c)) next infinity_missed;
      if k < String.length word - 1 then place next)
    word;
  place infinity;
  signed_result (Ir.double_constant t Float.infinity);
  place infinity_missed;
  let prefixed = label () and decimal = label () in
  let two_left = label () and unsigned = label () in
  branch (compare Equal at (reg unsigned_at)) unsigned decimal;
  place unsigned;
  branch (compare Greater_or_equal (Ir.arithmetic t Subtract last (reg at)) (imm 2)) two_left decimal;
  place two_left;
  let zero_first = label () in
  branch (compare Equal (byte_at at) (code '0')) zero_first decimal;
  place zero_first;
  let lowered = Ir.word_bitwise t Word_or (byte_at (Ir.arithmetic t Add at (imm 1))) (imm 0x20) in
  let radix = Ir.boolean_or t (compare Equal lowered (code 'x')) (Ir.boolean_or t (compare Equal lowered (code 'o')) (compare Equal lowered (code 'b'))) in
  branch radix prefixed decimal;
  place prefixed;
  let hex_test = compare Equal lowered (code 'x') in
  let limit = Ir.integer_select t hex_test ~yes:(variable 9) ~no:(Ir.integer_select t (compare Equal lowered (code 'o')) ~yes:(variable 7) ~no:(variable 1)) in
  let hex = Ir.integer_of_boolean t hex_test in
  let radix_at = Ir.integer_variable t in
  set radix_at (Ir.arithmetic t Add at (imm 2));
  let r_look = label () and r_next = label () in
  branch (compare Less radix_at (reg last)) r_look nan_given;
  place ~depth:1 r_look;
  let c = byte_at radix_at in
  let numeral = compare Below_or_equal (Ir.arithmetic t Subtract c (code '0')) (reg limit) in
  let letter = Ir.boolean_and t (compare Equal hex (imm 1)) (compare Below_or_equal (Ir.arithmetic t Subtract (Ir.word_bitwise t Word_or c (imm 0x20)) (code 'a')) (imm 5)) in
  branch (Ir.boolean_or t numeral letter) r_next nan_given;
  place ~depth:1 r_next;
  step radix_at 1;
  branch (compare Less radix_at (reg last)) r_look stopped;
  place decimal;
  let mantissa = variable 0 and significant = variable 0 and fraction = variable 0 and scale = variable 0 in
  let any = variable 0 and long = variable 0 in
  let digits ~in_fraction =
    let test = label () and look = label () and finished_digits = label () in
    jump test;
    place ~depth:1 test;
    branch (compare Less at (reg last)) look finished_digits;
    place ~depth:1 look;
    let d = Ir.arithmetic t Subtract (byte_at at) (code '0') in
    let digit = label () in
    branch (compare Below_or_equal d (imm 9)) digit finished_digits;
    place ~depth:1 digit;
    set_constant any 1;
    step at 1;
    let leading = label () and counted = label () and room = label () and full = label () and full_zero = label () and full_other = label () in
    branch (Ir.boolean_and t (compare Equal mantissa (imm 0)) (compare Equal d (imm 0))) leading counted;
    place ~depth:1 leading;
    if in_fraction then step fraction 1;
    jump test;
    place ~depth:1 counted;
    branch (compare Less significant (imm digits_most)) room full;
    place ~depth:1 room;
    ignore (Ir.arithmetic ~into:mantissa t Add (Ir.arithmetic t Multiply mantissa (imm 10)) (reg d));
    step significant 1;
    if in_fraction then step fraction 1;
    jump test;
    place ~depth:1 full;
    branch (compare Equal d (imm 0)) full_zero full_other;
    place ~depth:1 full_zero;
    if not in_fraction then step scale 1;
    jump test;
    place ~depth:1 full_other;
    set_constant long 1;
    jump test;
    place finished_digits
  in
  digits ~in_fraction:false;
  let point = label () and after_point = label () in
  let point_left = label () in
  branch (compare Less at (reg last)) point_left after_point;
  place point_left;
  branch (compare Equal (byte_at at) (code '.')) point after_point;
  place point;
  step at 1;
  digits ~in_fraction:true;
  jump after_point;
  place after_point;
  let read_some = label () in
  branch (compare Equal any (imm 0)) nan_given read_some;
  place read_some;
  let exponent = variable 0 and exponent_negative = variable 0 and exponent_digits = variable 0 in
  let marked = label () and no_exponent = label () and marked_left = label () in
  branch (compare Less at (reg last)) marked_left no_exponent;
  place marked_left;
  branch (compare Equal (Ir.word_bitwise t Word_or (byte_at at) (imm 0x20)) (code 'e')) marked no_exponent;
  place marked;
  step at 1;
  let sign_left = label () and exponent_signed = label () and exponent_minus = label () and exponent_other_sign = label () and exponent_plus = label () in
  branch (compare Less at (reg last)) sign_left exponent_signed;
  place sign_left;
  let e_first = byte_at at in
  branch (compare Equal e_first (code '-')) exponent_minus exponent_other_sign;
  place exponent_minus;
  set_constant exponent_negative 1;
  step at 1;
  jump exponent_signed;
  place exponent_other_sign;
  branch (compare Equal e_first (code '+')) exponent_plus exponent_signed;
  place exponent_plus;
  step at 1;
  jump exponent_signed;
  place exponent_signed;
  let e_test = label () and e_look = label () and e_digit = label () and e_done = label () and e_room = label () and e_counted = label () in
  jump e_test;
  place ~depth:1 e_test;
  branch (compare Less at (reg last)) e_look e_done;
  place ~depth:1 e_look;
  let ed = Ir.arithmetic t Subtract (byte_at at) (code '0') in
  branch (compare Below_or_equal ed (imm 9)) e_digit e_done;
  place ~depth:1 e_digit;
  step at 1;
  step exponent_digits 1;
  branch (compare Less_or_equal exponent_digits (imm exponent_digits_most)) e_room e_counted;
  place ~depth:1 e_room;
  ignore (Ir.arithmetic ~into:exponent t Add (Ir.arithmetic t Multiply exponent (imm 10)) (reg ed));
  jump e_test;
  place ~depth:1 e_counted;
  set_constant long 1;
  jump e_test;
  place e_done;
  let exponent_read = label () in
  branch (compare Equal exponent_digits (imm 0)) nan_given exponent_read;
  place exponent_read;
  jump no_exponent;
  place no_exponent;
  let whole = label () in
  branch (compare Equal at (reg last)) whole nan_given;
  place whole;
  let zero = label () and nonzero = label () in
  branch (compare Equal mantissa (imm 0)) zero nonzero;
  place zero;
  signed_result (Ir.double_constant t 0.0);
  place nonzero;
  let exact = label () in
  branch (compare Equal long (imm 1)) stopped exact;
  place exact;
  let written = Ir.integer_select t (compare Equal exponent_negative (imm 1)) ~yes:(Ir.negated t exponent) ~no:exponent in
  let power = Ir.arithmetic t Subtract (Ir.arithmetic t Add written (reg scale)) (reg fraction) in
  let near = label () in
  branch (Ir.boolean_and t (compare Less_or_equal power (imm exact_power_most)) (compare Greater_or_equal power (imm (- exact_power_most)))) near stopped;
  place near;
  let tens = Ir.double_variable t in
  Ir.double_move t tens (Ir.double_constant t 1.0);
  let count = Ir.integer_variable t in
  set count (Ir.absolute t power);
  let p_test = label () and p_step = label () and p_done = label () in
  jump p_test;
  place ~depth:1 p_test;
  branch (compare Greater count (imm 0)) p_step p_done;
  place ~depth:1 p_step;
  Ir.double_move t tens (Ir.double_arithmetic t Double_multiply tens (Ir.double_constant t 10.0));
  step count (-1);
  jump p_test;
  place p_done;
  let m = Ir.double_of_integer t mantissa in
  let up = label () and down = label () in
  branch (compare Greater_or_equal power (imm 0)) up down;
  place up;
  signed_result (Ir.double_arithmetic t Double_multiply m tens);
  place down;
  signed_result (Ir.double_arithmetic t Double_divide m tens);
  place nan_given;
  Ir.double_move t result (Ir.double_of_bits t (Ir.constant t canonical_nan));
  jump finished;
  place stopped;
  ignore (Ir.call t stop_name [] ~result:None);
  Ir.double_move t result (Ir.double_constant t 0.0);
  jump finished;
  place finished;
  Ir.terminate t (Return (Some (Double_register result)));
  Ir.finished t

let read t s =
  match Ir.call t name [ Reference_register s ] ~result:(Some Double_class) with
  | Some (Double_register d) -> d
  | _ -> failwith "x86 bug: rt.number_value_of_text with no double"
