(* Js_word (vm/js_word.ml), JavaScript's 32-bit word: each case states a
   rule of ECMAScript's ToInt32 and the bitwise operators beside its near
   miss, the answers written by hand (what node prints). *)

let failures = ref 0
let checks = ref 0

let check what truth =
  incr checks;
  if not truth then begin
    incr failures;
    Printf.printf "FAIL %s\n" what
  end

let () =
  let open Js_word in
  check "word_of: NaN and the infinities are 0" (word_of Float.nan = 0l && word_of Float.infinity = 0l && word_of Float.neg_infinity = 0l);
  check "word_of truncates toward zero" (word_of 3.9 = 3l && word_of (-3.9) = -3l && word_of (-0.0) = 0l);
  check "word_of is modulo 2^32: 2^32 - 1 is -1, 2^32 + 5 is 5, 2^31 is -2^31"
    (word_of 4294967295.0 = -1l && word_of 4294967301.0 = 5l && word_of 2147483648.0 = Int32.min_int);
  check "near miss: 2^31 - 1 stays, -2^31 stays, -2^31 - 1 is 2^31 - 1"
    (word_of 2147483647.0 = Int32.max_int && word_of (-2147483648.0) = Int32.min_int && word_of (-2147483649.0) = Int32.max_int);
  check "word_of past 2^53: 2^53 + 2 is 2, 1e21's low bits" (word_of 9007199254740994.0 = 2l && word_of 1e21 = -559939584l);
  check "unsigned_of_word: -1 is 2^32 - 1, 5 is 5" (unsigned_of_word (-1l) = 4294967295.0 && unsigned_of_word 5l = 5.0);
  check "~5 is -6, ~-1 is 0, ~2^32 is -1" (bit_not 5.0 = -6.0 && bit_not (-1.0) = 0.0 && bit_not 4294967296.0 = -1.0);
  check "& | ^ (12 and 10: 8, 14, 6)" (bit_and 12.0 10.0 = 8.0 && bit_or 12.0 10.0 = 14.0 && bit_xor 12.0 10.0 = 6.0);
  check "near miss: the answer is signed: 0xFFFFFFFF | 0 is -1" (bit_or 4294967295.0 0.0 = -1.0);
  check "<< (1 << 3 is 8, 1 << 31 is -2^31, 1 << 32 is 1)"
    (shift_left 1.0 3.0 = 8.0 && shift_left 1.0 31.0 = -2147483648.0 && shift_left 1.0 32.0 = 1.0);
  check ">> fills with the sign (-32 >> 2 is -8, -1 >> 31 is -1)" (shift_right (-32.0) 2.0 = -8.0 && shift_right (-1.0) 31.0 = -1.0);
  check ">>> fills with zeros, unsigned (-1 >>> 0 is 2^32 - 1, -1 >>> 31 is 1)"
    (shift_right_unsigned (-1.0) 0.0 = 4294967295.0 && shift_right_unsigned (-1.0) 31.0 = 1.0);
  check "near miss: a count is taken modulo 32 after ToUint32 (8 >> -1 is 0, 8 >> 33 is 4)"
    (shift_right 8.0 (-1.0) = 0.0 && shift_right 8.0 33.0 = 4.0);
  Printf.printf "%d of %d checks passed\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
