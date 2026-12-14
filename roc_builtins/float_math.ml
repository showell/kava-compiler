(* Roc's F64 transcendentals, ported exactly: the pinned Roc's
   src/builtins/float_math/ (0.1.0_RC1, commit 15177e91): f64.zig's pow, and
   its atan, which is the pinned Zig's std.math.atan (fdlibm's s_atan.c) as
   f64.zig copies it, bit for bit by its own test; ieee.zig's powFn and scalePowerOfTwo, tan.zig's sin64, cos64 and
   tan64, trig.zig's kernels, rem_pio2.zig and rem_pio2_large.zig. Those are
   fdlibm's and musl's algorithms, which Roc carries in its builtins so every
   target gives the same bits; the C library's (glibc's, OCaml's
   Float.sin and Float.pow) differ from them in the last bit on some inputs,
   which docs/VM.md's vm-numbers 1 oracle found. So the port computes them
   as Roc does, operation for operation, every one binary64 (OCaml's floats
   are, and ocamlopt fuses no multiply-add).

   The 32-bit words are Int32s, as the Zig's u32 and i32 are, so they hold
   the same bits on a 31- or 32-bit int (wasm_of_ocaml, js_of_ocaml); a
   word's comparisons are signed, so an unsigned one compares the word with
   its sign bit cleared ([abs_high_word]) or tests the sign first. The small
   fields taken from a word (an exponent, 20 bits of fraction) are ints. *)

let bits = Int64.bits_of_float
let of_bits = Int64.float_of_bits
let high_word x : int32 = Int64.to_int32 (Int64.shift_right_logical (bits x) 32)
let low_word x : int32 = Int64.to_int32 (bits x)

(* The high word of |x|: the sign bit cleared. *)
let abs_high_word x : int32 = Int32.logand (high_word x) 0x7fff_ffffl

(* The 11-bit biased exponent in a high word. *)
let exponent_of_high_word (high : int32) : int = Int32.to_int (Int32.shift_right_logical high 20) land 0x7ff

let with_high_word x (high : int32) =
  of_bits (Int64.logor (Int64.shift_left (Int64.of_int32 high) 32) (Int64.logand (bits x) 0xffff_ffffL))

(* [x] with its low word 0. *)
let without_low_word x = of_bits (Int64.logand (bits x) 0xffff_ffff_0000_0000L)
let positive_infinity = Float.infinity
let canonical_nan = of_bits 0x7ff8_0000_0000_0000L

(* ---- ieee.zig ---------------------------------------------------------- *)

(* scalePowerOfTwo(f64, 54, value, power): value * 2^power, with correct
   overflow, underflow and subnormal rounding. *)
let scale_power_of_two value power =
  let subnormal_scale_log2 = 54 in
  let subnormal_scale = Float.ldexp 1.0 subnormal_scale_log2 in
  let subnormal_unscale = Float.ldexp 1.0 (-subnormal_scale_log2) in
  let b = bits value in
  let sign = Int64.logand b Int64.min_int in
  let exponent = Int64.to_int (Int64.shift_right_logical b 52) land 0x7ff in
  if exponent = 0x7ff || Int64.logand b Int64.max_int = 0L then value
  else
    let b, exponent =
      if exponent = 0 then
        let scaled = value *. subnormal_scale in
        let b = bits scaled in
        (b, (Int64.to_int (Int64.shift_right_logical b 52) land 0x7ff) - subnormal_scale_log2)
      else (b, exponent)
    in
    let sign_and_mantissa = Int64.logand b 0x800f_ffff_ffff_ffffL in
    let new_exponent = exponent + power in
    if new_exponent >= 0x7ff then of_bits (Int64.logor sign 0x7ff0_0000_0000_0000L)
    else if new_exponent > 0 then of_bits (Int64.logor sign_and_mantissa (Int64.shift_left (Int64.of_int new_exponent) 52))
    else if new_exponent <= -subnormal_scale_log2 then of_bits sign
    else
      let adjusted_power = new_exponent + subnormal_scale_log2 in
      of_bits (Int64.logor sign_and_mantissa (Int64.shift_left (Int64.of_int adjusted_power) 52)) *. subnormal_unscale

let is_odd_integer value =
  let abs_bits = Int64.logand (bits value) Int64.max_int in
  if Int64.compare abs_bits 0x4340_0000_0000_0000L >= 0 then false
  else if Float.trunc value <> value then false
  else Int64.logand (Int64.of_float value) 1L <> 0L

(* ---- f64.zig's pow ------------------------------------------------------- *)

let bp = [| 1.0; 1.5 |]
let dp_high = [| 0.0; 5.84962487220764160156e-01 |]
let dp_low = [| 0.0; 1.35003920212974897128e-08 |]
let two_to_53 = 9007199254740992.0
let l1 = 5.99999999999994648725e-01
let l2 = 4.28571428578550184252e-01
let l3 = 3.33333329818377432918e-01
let l4 = 2.72728123808534006489e-01
let l5 = 2.30660745775561754067e-01
let l6 = 2.06975017800338417784e-01
let p1 = 1.66666666666666019037e-01
let p2 = -2.77777777770155933842e-03
let p3 = 6.61375632143793436117e-05
let p4 = -1.65339022054652515390e-06
let p5 = 4.13813679705723846039e-08
let ln2 = 6.93147180559945286227e-01
let ln2_high = 6.93147182464599609375e-01
let ln2_low = -1.90465429995776804525e-09
let overflow_tail = 8.0085662595372944372e-017
let inv_ln2 = 1.44269504088896338700e+00
let inv_ln2_high = 1.44269502162933349609e+00
let inv_ln2_low = 1.92596299112661746887e-08
let cp = 9.61796693925975554329e-01
let cp_high = 9.61796700954437255859e-01
let cp_low = -7.02846165095275826516e-09

exception Return of float

(* c0 + w * (c1 + w * (... + w * cn)), each operation in that order, as the
   Zig writes its nested polynomials. *)
let rec poly w = function [] -> 0.0 | [ c ] -> c | c :: rest -> c +. (w *. poly w rest)

(* The magnitude of base^exponent for a positive, finite, nonzero base and a
   finite, nonzero exponent: fdlibm's non-FMA path. *)
let finite_power_magnitude base exponent =
  try
    let abs_base = ref base in
    let base_high = ref (high_word !abs_base) in
    let exponent_high = high_word exponent in
    let exponent_abs_high = Int32.logand exponent_high 0x7fff_ffffl in
    let exponent_is_negative = exponent_high < 0l in
    let log2_high_part, log2_low_part =
      if exponent_abs_high > 0x41e0_0000l then begin
        if exponent_abs_high > 0x43f0_0000l then begin
          if !base_high <= 0x3fef_ffffl then raise (Return (if exponent_is_negative then positive_infinity else 0.0));
          if !base_high >= 0x3ff0_0000l then raise (Return (if exponent_is_negative then 0.0 else positive_infinity))
        end;
        if !base_high < 0x3fef_ffffl then raise (Return (if exponent_is_negative then positive_infinity else 0.0));
        if !base_high > 0x3ff0_0000l then raise (Return (if exponent_is_negative then 0.0 else positive_infinity));
        let difference = !abs_base -. 1.0 in
        let correction = difference *. difference *. (0.5 -. (difference *. (0.3333333333333333333333 -. (difference *. 0.25)))) in
        let high_product = inv_ln2_high *. difference in
        let low_product = (difference *. inv_ln2_low) -. (correction *. inv_ln2) in
        let high_part = without_low_word (high_product +. low_product) in
        (high_part, low_product -. (high_part -. high_product))
      end
      else begin
        let base_exponent = ref 0 in
        if !base_high < 0x0010_0000l then begin
          abs_base := !abs_base *. two_to_53;
          base_exponent := !base_exponent - 53;
          base_high := high_word !abs_base
        end;
        base_exponent := !base_exponent + (exponent_of_high_word !base_high - 0x3ff);
        let fraction_high = Int32.to_int (Int32.logand !base_high 0x000f_ffffl) in
        let interval =
          if fraction_high <= 0x3988e then 0
          else if fraction_high < 0xbb67a then 1
          else begin
            base_exponent := !base_exponent + 1;
            0
          end
        in
        base_high := Int32.of_int (fraction_high lor 0x3ff0_0000);
        if fraction_high >= 0xbb67a then base_high := Int32.sub !base_high 0x0010_0000l;
        abs_base := with_high_word !abs_base !base_high;
        let numerator = !abs_base -. bp.(interval) in
        let reciprocal = 1.0 /. (!abs_base +. bp.(interval)) in
        let s = numerator *. reciprocal in
        let s_high = without_low_word s in
        let t_high =
          with_high_word 0.0
            (Int32.add (Int32.add (Int32.logor (Int32.shift_right_logical !base_high 1) 0x2000_0000l) 0x0008_0000l) (Int32.of_int (interval lsl 18)))
        in
        let t_low = !abs_base -. (t_high -. bp.(interval)) in
        let s_low = reciprocal *. ((numerator -. (s_high *. t_high)) -. (s_high *. t_low)) in
        let s_squared = s *. s in
        let ss = s_squared in
        let series = poly ss [ l1; l2; l3; l4; l5; l6 ] in
        let remainder = ss *. ss *. series in
        let remainder = remainder +. (s_low *. (s_high +. s)) in
        let s_high_squared = s_high *. s_high in
        let series_high = without_low_word (3.0 +. s_high_squared +. remainder) in
        let series_low = remainder -. ((series_high -. 3.0) -. s_high_squared) in
        let product_high = s_high *. series_high in
        let product_low = (s_low *. series_high) +. (series_low *. s) in
        let p_high = without_low_word (product_high +. product_low) in
        let p_low = product_low -. (p_high -. product_high) in
        let z_high = cp_high *. p_high in
        let z_low = (cp_low *. p_high) +. (p_low *. cp) +. dp_low.(interval) in
        let float_base_exponent = float_of_int !base_exponent in
        let high_part = without_low_word (z_high +. z_low +. dp_high.(interval) +. float_base_exponent) in
        (high_part, z_low -. (((high_part -. float_base_exponent) -. dp_high.(interval)) -. z_high))
      end
    in
    let exponent_high_part = without_low_word exponent in
    let product_low = ((exponent -. exponent_high_part) *. log2_high_part) +. (exponent *. log2_low_part) in
    let product_high = ref (exponent_high_part *. log2_high_part) in
    let product = !product_high +. product_low in
    let product_high_word = high_word product in
    let product_low_word = low_word product in
    if product_high_word >= 0x4090_0000l then begin
      if product_high_word <> 0x4090_0000l || product_low_word <> 0l then raise (Return positive_infinity);
      if product_low +. overflow_tail > product -. !product_high then raise (Return positive_infinity)
    end
    else if product_high_word < 0l && Int32.logand product_high_word 0x7fff_ffffl >= 0x4090_cc00l then begin
      if product_high_word <> 0xc090_cc00l || product_low_word <> 0l then raise (Return 0.0);
      if product_low <= product -. !product_high then raise (Return 0.0)
    end;
    let product_abs_high = Int32.logand product_high_word 0x7fff_ffffl in
    let reduced_exponent = exponent_of_high_word product_abs_high - 0x3ff in
    let scale_exponent = ref 0 in
    if product_abs_high > 0x3fe0_0000l then begin
      let rounded_high = Int32.add product_high_word (Int32.of_int (0x0010_0000 asr (reduced_exponent + 1))) in
      let reduced_exponent = exponent_of_high_word rounded_high - 0x3ff in
      let truncated_high = Int32.logand rounded_high (Int32.lognot (Int32.of_int (0x000f_ffff lsr reduced_exponent))) in
      let rounded_value = with_high_word 0.0 truncated_high in
      scale_exponent := (Int32.to_int (Int32.logand rounded_high 0x000f_ffffl) lor 0x0010_0000) lsr (20 - reduced_exponent);
      if product_high_word < 0l then scale_exponent := - !scale_exponent;
      product_high := !product_high -. rounded_value
    end;
    let product_high = !product_high in
    let residual = without_low_word (product_low +. product_high) in
    let residual_high = residual *. ln2_high in
    let residual_low = ((product_low -. (residual -. product_high)) *. ln2) +. (residual *. ln2_low) in
    let exp_argument = residual_high +. residual_low in
    let exp_tail = residual_low -. (exp_argument -. residual_high) in
    let square = exp_argument *. exp_argument in
    let correction = exp_argument -. (square *. poly square [ p1; p2; p3; p4; p5 ]) in
    let approximation = (exp_argument *. correction /. (correction -. 2.0)) -. (exp_tail +. (exp_argument *. exp_tail)) in
    let exp_argument = 1.0 -. (approximation -. exp_argument) in
    scale_power_of_two exp_argument !scale_exponent
  with Return r -> r

(* ieee.zig's powFn over finite_power_magnitude: every special case, then the
   kernel. *)
let rec pow b e =
  if e = 0.0 || b = 1.0 then 1.0
  else
    let base_bits = bits b and exponent_bits = bits e in
    let base_abs = Int64.logand base_bits Int64.max_int and exponent_abs = Int64.logand exponent_bits Int64.max_int in
    let infinity_bits = 0x7ff0_0000_0000_0000L in
    if Int64.compare base_abs infinity_bits > 0 || Int64.compare exponent_abs infinity_bits > 0 then canonical_nan
    else if e = 1.0 then b
    else if e = -1.0 then 1.0 /. b
    else if e = 2.0 then b *. b
    else if base_abs = 0L then
      if e < 0.0 then if is_odd_integer e then of_bits (Int64.logor (Int64.logand base_bits Int64.min_int) infinity_bits) else positive_infinity
      else if is_odd_integer e then b
      else 0.0
    else if exponent_abs = infinity_bits then
      if b = -1.0 then 1.0 else if Float.abs b < 1.0 = (e > 0.0) then 0.0 else positive_infinity
    else if base_abs = infinity_bits then
      if Int64.compare base_bits 0L < 0 then pow (of_bits (Int64.logand base_bits Int64.min_int)) (-.e)
      else if e < 0.0 then 0.0
      else positive_infinity
    else if e = 0.5 then Float.sqrt b
    else if e = -0.5 then 1.0 /. Float.sqrt b
    else
      let exponent_is_integer = Float.trunc e = e in
      if b < 0.0 && not exponent_is_integer then canonical_nan
      else
        let result = finite_power_magnitude (Float.abs b) e in
        if b < 0.0 && is_odd_integer e then -.result else result

(* ---- f64.zig's atan: Zig std's atan (fdlibm's s_atan.c) ---------------- *)

let atan_high = [| 4.63647609000806093515e-01; 7.85398163397448278999e-01; 9.82793723247329054082e-01; 1.57079632679489655800e+00 |]
let atan_low = [| 2.26987774529616870924e-17; 3.06161699786838301793e-17; 1.39033110312309984516e-17; 6.12323399573676603587e-17 |]

let atan_coefficients =
  [| 3.33333333333329318027e-01; -1.99999999998764832476e-01; 1.42857142725034663711e-01; -1.11111104054623557880e-01;
     9.09088713343650656196e-02; -7.69187620504482999495e-02; 6.66107313738753120669e-02; -5.83357013379057348645e-02;
     4.97687799461593236017e-02; -3.65315727442169155270e-02; 1.62858201153657823623e-02 |]

let atan value =
  let c = atan_coefficients in
  let high_word = abs_high_word value in
  let negative = Int64.compare (bits value) 0L < 0 in
  if high_word >= 0x4410_0000l then
    if Float.is_nan value then value
    else
      let result = atan_high.(3) +. 0x1p-120 in
      if negative then -.result else result
  else if high_word < 0x3fdc_0000l && high_word < 0x3e40_0000l then value
  else
    let reduced, identity =
      if high_word < 0x3fdc_0000l then (value, -1)
      else
        let magnitude = Float.abs value in
        if high_word < 0x3ff3_0000l then
          if high_word < 0x3fe6_0000l then (((2.0 *. magnitude) -. 1.0) /. (2.0 +. magnitude), 0)
          else ((magnitude -. 1.0) /. (magnitude +. 1.0), 1)
        else if high_word < 0x4003_8000l then ((magnitude -. 1.5) /. (1.0 +. (1.5 *. magnitude)), 2)
        else (-1.0 /. magnitude, 3)
    in
    let z = reduced *. reduced in
    let w = z *. z in
    let odd = z *. poly w [ c.(0); c.(2); c.(4); c.(6); c.(8); c.(10) ] in
    let even = w *. poly w [ c.(1); c.(3); c.(5); c.(7); c.(9) ] in
    if identity >= 0 then
      let result = atan_high.(identity) -. ((reduced *. (odd +. even)) -. atan_low.(identity) -. reduced) in
      if negative then -.result else result
    else reduced -. (reduced *. (odd +. even))

(* ---- trig.zig's kernels -------------------------------------------------- *)

let kernel_cos x y =
  let c1 = 4.16666666666666019037e-02 and c2 = -1.38888888888741095749e-03 and c3 = 2.48015872894767294178e-05 in
  let c4 = -2.75573143513906633035e-07 and c5 = 2.08757232129817482790e-09 and c6 = -1.13596475577881948265e-11 in
  let z = x *. x in
  let zs = z *. z in
  let r = (z *. poly z [ c1; c2; c3 ]) +. (zs *. zs *. poly z [ c4; c5; c6 ]) in
  let hz = 0.5 *. z in
  let w = 1.0 -. hz in
  w +. (((1.0 -. w) -. hz) +. ((z *. r) -. (x *. y)))

let kernel_sin x y y_is_zero_flag =
  let s1 = -1.66666666666666324348e-01 and s2 = 8.33333333332248946124e-03 and s3 = -1.98412698298579493134e-04 in
  let s4 = 2.75573137070700676789e-06 and s5 = -2.50507602534068634195e-08 and s6 = 1.58969099521155010221e-10 in
  let z = x *. x in
  let w = z *. z in
  let r = s2 +. (z *. poly z [ s3; s4 ]) +. (z *. w *. poly z [ s5; s6 ]) in
  let v = z *. x in
  if y_is_zero_flag = 0 then x +. (v *. (s1 +. (z *. r))) else x -. (((z *. ((0.5 *. y) -. (v *. r))) -. y) -. (v *. s1))

let tan_t =
  [| 3.33333333333334091986e-01; 1.33333333333201242699e-01; 5.39682539762260521377e-02; 2.18694882948595424599e-02;
     8.86323982359930005737e-03; 3.59207910759131235356e-03; 1.45620945432529025516e-03; 5.88041240820264096874e-04;
     2.46463134818469906812e-04; 7.81794442939557092300e-05; 7.14072491382608190305e-05; -1.85586374855275456654e-05;
     2.59073051863633712884e-05 |]

let kernel_tan x y odd =
  let t = tan_t in
  let pio4 = 7.85398163397448278999e-01 and pio4lo = 3.06161699786838301793e-17 in
  let hx = high_word x in
  let big = Int32.logand hx 0x7fffffffl >= 0x3FE59428l in
  let sign = hx < 0l in
  let x, y =
    if big then
      let x, y = if sign then (-.x, -.y) else (x, y) in
      ((pio4 -. x) +. (pio4lo -. y), 0.0)
    else (x, y)
  in
  let z = x *. x in
  let w = z *. z in
  let r = poly w [ t.(1); t.(3); t.(5); t.(7); t.(9); t.(11) ] in
  let v = z *. poly w [ t.(2); t.(4); t.(6); t.(8); t.(10); t.(12) ] in
  let s = z *. x in
  let r = y +. (z *. ((s *. (r +. v)) +. y)) +. (s *. t.(0)) in
  let w = x +. r in
  if big then
    let s = if odd then -1.0 else 1.0 in
    let v = s -. (2.0 *. (x +. (r -. (w *. w /. (w +. s))))) in
    if sign then -.v else v
  else if not odd then w
  else
    let w0 = of_bits (Int64.logand (bits w) 0xffff_ffff_0000_0000L) in
    let v = r -. (w0 -. x) in
    let a = -1.0 /. w in
    let a0 = of_bits (Int64.logand (bits a) 0xffff_ffff_0000_0000L) in
    a0 +. (a *. (1.0 +. (a0 *. w0) +. (a0 *. v)))

(* ---- rem_pio2_large.zig -------------------------------------------------- *)

let ipio2 =
  [|
    0xA2F983; 0x6E4E44; 0x1529FC; 0x2757D1; 0xF534DD; 0xC0DB62;
    0x95993C; 0x439041; 0xFE5163; 0xABDEBB; 0xC561B7; 0x246E3A;
    0x424DD2; 0xE00649; 0x2EEA09; 0xD1921C; 0xFE1DEB; 0x1CB129;
    0xA73EE8; 0x8235F5; 0x2EBB44; 0x84E99C; 0x7026B4; 0x5F7E41;
    0x3991D6; 0x398353; 0x39F49C; 0x845F8B; 0xBDF928; 0x3B1FF8;
    0x97FFDE; 0x05980F; 0xEF2F11; 0x8B5A0A; 0x6D1F6D; 0x367ECF;
    0x27CB09; 0xB74F46; 0x3F669E; 0x5FEA2D; 0x7527BA; 0xC7EBE5;
    0xF17B3D; 0x0739F7; 0x8A5292; 0xEA6BFB; 0x5FB11F; 0x8D5D08;
    0x560330; 0x46FC7B; 0x6BABF0; 0xCFBC20; 0x9AF436; 0x1DA9E3;
    0x91615E; 0xE61B08; 0x659985; 0x5F14A0; 0x68408D; 0xFFD880;
    0x4D7327; 0x310606; 0x1556CA; 0x73A8C9; 0x60E27B; 0xC08C6B;
    0x47C419; 0xC367CD; 0xDCE809; 0x2A8359; 0xC4768B; 0x961CA6;
    0xDDAF44; 0xD15719; 0x053EA5; 0xFF0705; 0x3F7E33; 0xE832C2;
    0xDE4F98; 0x327DBB; 0xC33D26; 0xEF6B1E; 0x5EF89F; 0x3A1F35;
    0xCAF27F; 0x1D87F1; 0x21907C; 0x7C246A; 0xFA6ED5; 0x772D30;
    0x433B15; 0xC614B5; 0x9D19C3; 0xC2C4AD; 0x414D2C; 0x5D000C;
    0x467D86; 0x2D71E3; 0x9AC69B; 0x006233; 0x7CD2B4; 0x97A7B4;
    0xD55537; 0xF63ED7; 0x1810A3; 0xFC764D; 0x2A9D64; 0xABD770;
    0xF87C63; 0x57B07A; 0xE71517; 0x5649C0; 0xD9D63B; 0x3884A7;
    0xCB2324; 0x778AD6; 0x23545A; 0xB91F00; 0x1B0AF1; 0xDFCE19;
    0xFF319F; 0x6A1E66; 0x615799; 0x47FBAC; 0xD87F7E; 0xB76522;
    0x89E832; 0x60BFE6; 0xCDC4EF; 0x09366C; 0xD43F5D; 0xD7DE16;
    0xDE3B58; 0x929BDE; 0x2822D2; 0xE88628; 0x4D58E2; 0x32CAC6;
    0x16E308; 0xCB7DE0; 0x50C017; 0xA71DF3; 0x5BE018; 0x34132E;
    0x621283; 0x014883; 0x5B8EF5; 0x7FB0AD; 0xF2E91E; 0x434A48;
    0xD36710; 0xD8DDAA; 0x425FAE; 0xCE616A; 0xA4280A; 0xB499D3;
    0xF2A606; 0x7F775C; 0x83C2A3; 0x883C61; 0x78738A; 0x5A8CAF;
    0xBDD76F; 0x63A62D; 0xCBBFF4; 0xEF818D; 0x67C126; 0x45CA55;
    0x36D9CA; 0xD2A828; 0x8D61C2; 0x77C912; 0x142604; 0x9B4612;
    0xC459C4; 0x44C5C8; 0x91B24D; 0xF31700; 0xAD43D4; 0xE54929;
    0x10D5FD; 0xFCBE00; 0xCC941E; 0xEECE70; 0xF53E13; 0x80F1EC;
    0xC3E7B3; 0x28F8C7; 0x940593; 0x3E71C1; 0xB3092E; 0xF3450B;
    0x9C1288; 0x7B20AB; 0x9FB52E; 0xC29247; 0x2F327B; 0x6D550C;
    0x90A772; 0x1FE76B; 0x96CB31; 0x4A1679; 0xE27941; 0x89DFF4;
    0x9794E8; 0x84E6E2; 0x973199; 0x6BED88; 0x365F5F; 0x0EFDBB;
    0xB49A48; 0x6CA467; 0x427271; 0x325D8D; 0xB8159F; 0x09E5BC;
    0x25318D; 0x3974F7; 0x1C0530; 0x010C0D; 0x68084B; 0x58EE2C;
    0x90AA47; 0x02E774; 0x24D6BD; 0xA67DF7; 0x72486E; 0xEF169F;
    0xA6948E; 0xF691B4; 0x5153D1; 0xF20ACF; 0x339820; 0x7E4BF5;
    0x6863B2; 0x5F3EDD; 0x035D40; 0x7F8985; 0x295255; 0xC06437;
    0x10D86D; 0x324832; 0x754C5B; 0xD4714E; 0x6E5445; 0xC1090B;
    0x69F52A; 0xD56614; 0x9D0727; 0x50045D; 0xDB3BB4; 0xC576EA;
    0x17F987; 0x7D6B49; 0xBA271D; 0x296996; 0xACCCC6; 0x5414AD;
    0x6AE290; 0x89D988; 0x50722C; 0xBEA404; 0x940777; 0x7030F3;
    0x27FC00; 0xA871EA; 0x49C266; 0x3DE064; 0x83DD97; 0x973FA3;
    0xFD9443; 0x8C860D; 0xDE4131; 0x9D3992; 0x8C70DD; 0xE7B717;
    0x3BDF08; 0x2B3715; 0xA0805C; 0x93805A; 0x921110; 0xD8E80F;
    0xAF806C; 0x4BFFDB; 0x0F9038; 0x761859; 0x15A562; 0xBBCB61;
    0xB989C7; 0xBD4010; 0x04F2D2; 0x277549; 0xF6B6EB; 0xBB22DB;
    0xAA140A; 0x2F2689; 0x768364; 0x333B09; 0x1A940E; 0xAA3A51;
    0xC2A31D; 0xAEEDAF; 0x12265C; 0x4DC26D; 0x9C7A2D; 0x9756C0;
    0x833F03; 0xF6F009; 0x8C402B; 0x99316D; 0x07B439; 0x15200C;
    0x5BC3D8; 0xC492F5; 0x4BADC6; 0xA5CA4E; 0xCD37A7; 0x36A9E6;
    0x9492AB; 0x6842DD; 0xDE6319; 0xEF8C76; 0x528B68; 0x37DBFC;
    0xABA1AE; 0x3115DF; 0xA1AE00; 0xDAFB0C; 0x664D64; 0xB705ED;
    0x306529; 0xBF5657; 0x3AFF47; 0xB9F96A; 0xF3BE75; 0xDF9328;
    0x3080AB; 0xF68C66; 0x15CB04; 0x0622FA; 0x1DE4D9; 0xA4B33D;
    0x8F1B57; 0x09CD36; 0xE9424E; 0xA4BE13; 0xB52333; 0x1AAAF0;
    0xA8654F; 0xA5C1D2; 0x0F3F0B; 0xCD785B; 0x76F923; 0x048B7B;
    0x721789; 0x53A6C6; 0xE26E6F; 0x00EBEF; 0x584A9B; 0xB7DAC4;
    0xBA66AA; 0xCFCF76; 0x1D02D1; 0x2DF1B1; 0xC1998C; 0x77ADC3;
    0xDA4886; 0xA05DF7; 0xF480C6; 0x2FF0AC; 0x9AECDD; 0xBC5C3F;
    0x6DDED0; 0x1FC790; 0xB6DB2A; 0x3A25A3; 0x9AAF00; 0x9353AD;
    0x0457B6; 0xB42D29; 0x7E804B; 0xA707DA; 0x0EAA76; 0xA1597B;
    0x2A1216; 0x2DB7DC; 0xFDE5FA; 0xFEDB89; 0xFDBE89; 0x6C76E4;
    0xFCA906; 0x70803E; 0x156E85; 0xFF87FD; 0x073E28; 0x336761;
    0x86182A; 0xEABD4D; 0xAFE7B3; 0x6E6D8F; 0x396795; 0x5BBF31;
    0x48D784; 0x16DF30; 0x432DC7; 0x356125; 0xCE70C9; 0xB8CB30;
    0xFD6CBF; 0xA200A4; 0xE46C05; 0xA0DD5A; 0x476F21; 0xD21262;
    0x845CB9; 0x496170; 0xE0566B; 0x015299; 0x375550; 0xB7D51E;
    0xC4F133; 0x5F6E13; 0xE4305D; 0xA92E85; 0xC3B21D; 0x3632A1;
    0xA4B708; 0xD4B1EA; 0x21F716; 0xE4698F; 0x77FF27; 0x80030C;
    0x2D408D; 0xA0CD4F; 0x99A520; 0xD3A2B3; 0x0A5D2F; 0x42F9B4;
    0xCBDA11; 0xD0BE7D; 0xC1DB9B; 0xBD17AB; 0x81A2CA; 0x5C6A08;
    0x17552E; 0x550027; 0xF0147F; 0x8607E1; 0x640B14; 0x8D4196;
    0xDEBE87; 0x2AFDDA; 0xB6256B; 0x34897B; 0xFEF305; 0x9EBFB9;
    0x4F6A68; 0xA82A4A; 0x5AC44F; 0xBCF82D; 0x985AD7; 0x95C7F4;
    0x8D4D0D; 0xA63A20; 0x5F57A4; 0xB13F14; 0x953880; 0x0120CC;
    0x86DD71; 0xB6DEC9; 0xF560BF; 0x11654D; 0x6B0701; 0xACB08C;
    0xD0C0B2; 0x485551; 0x0EFB1E; 0xC37295; 0x3B06A3; 0x3540C0;
    0x7BDC06; 0xCC45E0; 0xFA294E; 0xC8CAD6; 0x41F3E8; 0xDE647C;
    0xD8649B; 0x31BED9; 0xC397A4; 0xD45877; 0xC5E369; 0x13DAF0;
    0x3C3ABA; 0x461846; 0x5F7555; 0xF5BDD2; 0xC6926E; 0x5D2EAC;
    0xED440E; 0x423E1C; 0x87C461; 0xE9FD29; 0xF3D6E7; 0xCA7C22;
    0x35916F; 0xC5E008; 0x8DD7FF; 0xE26A6E; 0xC6FDB0; 0xC10893;
    0x745D7C; 0xB2AD6B; 0x9D6ECD; 0x7B723E; 0x6A11C6; 0xA9CFF7;
    0xDF7329; 0xBAC9B5; 0x5100B7; 0x0DB2E2; 0x24BA74; 0x607DE5;
    0x8AD874; 0x2C150D; 0x0C1881; 0x94667E; 0x162901; 0x767A9F;
    0xBEFDFD; 0xEF4556; 0x367ED9; 0x13D9EC; 0xB9BA8B; 0xFC97C4;
    0x27A831; 0xC36EF1; 0x36C594; 0x56A8D8; 0xB5A8B4; 0x0ECCCF;
    0x2D8912; 0x34576F; 0x89562C; 0xE3CE99; 0xB920D6; 0xAA5E6B;
    0x9C2A3E; 0xCC5F11; 0x4A0BFD; 0xFBF4E1; 0x6D3B8E; 0x2C86E2;
    0x84D4E9; 0xA9B4FC; 0xD1EEEF; 0xC9352E; 0x61392F; 0x442138;
    0xC8D91B; 0x0AFC81; 0x6A4AFB; 0xD81C2F; 0x84B453; 0x8C994E;
    0xCC2254; 0xDC552A; 0xD6C6C0; 0x96190B; 0xB8701A; 0x649569;
    0x605A26; 0xEE523F; 0x0F117F; 0x11B5F4; 0xF5CBFC; 0x2DBC34;
    0xEEBC34; 0xCC5DE8; 0x605EDD; 0x9B8E67; 0xEF3392; 0xB817C9;
    0x9B5861; 0xBC57E1; 0xC68351; 0x103ED8; 0x4871DD; 0xDD1C2D;
    0xA118AF; 0x462C21; 0xD7F359; 0x987AD9; 0xC0549E; 0xFA864F;
    0xFC0656; 0xAE79E5; 0x362289; 0x22AD38; 0xDC9367; 0xAAE855;
    0x382682; 0x9BE7CA; 0xA40D51; 0xB13399; 0x0ED7A9; 0x480569;
    0xF0B265; 0xA7887F; 0x974C88; 0x36D1F9; 0xB39221; 0x4A827B;
    0x21CF98; 0xDC9F40; 0x5547DC; 0x3A74E1; 0x42EB67; 0xDF9DFE;
    0x5FD45E; 0xA4677B; 0x7AACBA; 0xA2F655; 0x23882B; 0x55BA41;
    0x086E59; 0x862A21; 0x834739; 0xE6E389; 0xD49EE5; 0x40FB49;
    0xE956FF; 0xCA0F1C; 0x8A59C5; 0x2BFA94; 0xC5C1D3; 0xCFC50F;
    0xAE5ADB; 0x86C547; 0x624385; 0x3B8621; 0x94792C; 0x876110;
    0x7B4C2A; 0x1A2C80; 0x12BF43; 0x902688; 0x893C78; 0xE4C4A8;
    0x7BDBE5; 0xC23AC4; 0xEAF426; 0x8A67F7; 0xBF920D; 0x2BA365;
    0xB1933D; 0x0B7CBD; 0xDC51A4; 0x63DD27; 0xDDE169; 0x19949A;
    0x9529A8; 0x28CE68; 0xB4ED09; 0x209F44; 0xCA984E; 0x638270;
    0x237C7E; 0x32B90F; 0x8EF5A7; 0xE75614; 0x08F121; 0x2A9DB5;
    0x4D7E6F; 0x5119A5; 0xABF9B5; 0xD6DF82; 0x61DD96; 0x023616;
    0x9F3AC4; 0xA1A283; 0x6DED72; 0x7A8D39; 0xA9B882; 0x5C326B;
    0x5B2746; 0xED3400; 0x7700D2; 0x55F4FC; 0x4D5901; 0x8071E0;
  |]

let pio2_table =
  [| 1.57079625129699707031e+00; 7.54978941586159635335e-08; 5.39030252995776476554e-15; 3.28200341580791294123e-22;
     1.27065575308067607349e-29; 1.22933308981111328932e-36; 2.73370053816464559624e-44; 2.16741683877804819444e-51 |]

let floor_nonnegative value =
  let b = bits value in
  let biased_exponent = Int64.to_int (Int64.shift_right_logical b 52) land 0x7ff in
  if biased_exponent < 0x3ff then 0.0
  else
    let exponent = biased_exponent - 0x3ff in
    if exponent >= 52 then value
    else
      let fractional_mask = Int64.sub (Int64.shift_left 1L (52 - exponent)) 1L in
      of_bits (Int64.logand b (Int64.lognot fractional_mask))

let scalbn = Float.ldexp
let trunc_int z = int_of_float z

(* rem_pio2_large with prec 1 (53 bits, jk = 4): the last three bits of N,
   with y.(0) + y.(1) = x - N*pi/2. *)
let rem_pio2_large x y e0 nx =
  let jk = 4 in
  let jp = jk in
  let jx = nx - 1 in
  let jv = let d = e0 - 3 in let q = if d >= 0 then d / 24 else -((-d + 23) / 24) in if q < 0 then 0 else q in
  let q0 = ref (e0 - (24 * (jv + 1))) in
  let iq = Array.make 20 0 and f = Array.make 20 0.0 and fq = Array.make 20 0.0 and q = Array.make 20 0.0 in
  let j = ref (jv - jx) in
  for i = 0 to jx + jk do
    f.(i) <- (if !j < 0 then 0.0 else float_of_int ipio2.(!j));
    incr j
  done;
  for i = 0 to jk do
    let fw = ref 0.0 in
    for j = 0 to jx do
      fw := !fw +. (x.(j) *. f.(jx + i - j))
    done;
    q.(i) <- !fw
  done;
  let jz = ref jk in
  let rec recompute () =
    let z = ref q.(!jz) in
    let i = ref 0 and j = ref !jz in
    while !j > 0 do
      let fw = float_of_int (trunc_int (0x1p-24 *. !z)) in
      iq.(!i) <- trunc_int (!z -. (0x1p24 *. fw));
      z := q.(!j - 1) +. fw;
      incr i;
      decr j
    done;
    z := scalbn !z !q0;
    z := !z -. (8.0 *. floor_nonnegative (!z *. 0.125));
    let n = ref (trunc_int !z) in
    z := !z -. float_of_int !n;
    let ih = ref 0 in
    if !q0 > 0 then begin
      let i = iq.(!jz - 1) asr (24 - !q0) in
      n := !n + i;
      iq.(!jz - 1) <- iq.(!jz - 1) - (i lsl (24 - !q0));
      ih := iq.(!jz - 1) asr (23 - !q0)
    end
    else if !q0 = 0 then ih := iq.(!jz - 1) asr 23
    else if !z >= 0.5 then ih := 2;
    if !ih > 0 then begin
      incr n;
      let carry = ref 0 in
      for i = 0 to !jz - 1 do
        let j = iq.(i) in
        if !carry = 0 then begin
          if j <> 0 then begin
            carry := 1;
            iq.(i) <- 0x1000000 - j
          end
        end
        else iq.(i) <- 0xffffff - j
      done;
      if !q0 > 0 then begin
        match !q0 with
        | 1 -> iq.(!jz - 1) <- iq.(!jz - 1) land 0x7fffff
        | 2 -> iq.(!jz - 1) <- iq.(!jz - 1) land 0x3fffff
        | _ -> assert false
      end;
      if !ih = 2 then begin
        z := 1.0 -. !z;
        if !carry <> 0 then z := !z -. scalbn 1.0 !q0
      end
    end;
    let again =
      if !z = 0.0 then begin
        let j = ref 0 in
        for i = !jz - 1 downto jk do
          j := !j lor iq.(i)
        done;
        if !j = 0 then begin
          let k = ref 1 in
          while iq.(jk - !k) = 0 do
            incr k
          done;
          for i = !jz + 1 to !jz + !k do
            f.(jx + i) <- float_of_int ipio2.(jv + i);
            let fw = ref 0.0 in
            for j = 0 to jx do
              fw := !fw +. (x.(j) *. f.(jx + i - j))
            done;
            q.(i) <- !fw
          done;
          jz := !jz + !k;
          true
        end
        else false
      end
      else false
    in
    if again then recompute ()
    else begin
      if !z = 0.0 then begin
        decr jz;
        q0 := !q0 - 24;
        while iq.(!jz) = 0 do
          decr jz;
          q0 := !q0 - 24
        done
      end
      else begin
        z := scalbn !z (- !q0);
        if !z >= 0x1p24 then begin
          let fw = float_of_int (trunc_int (0x1p-24 *. !z)) in
          iq.(!jz) <- trunc_int (!z -. (0x1p24 *. fw));
          incr jz;
          q0 := !q0 + 24;
          iq.(!jz) <- trunc_int fw
        end
        else iq.(!jz) <- trunc_int !z
      end;
      let fw = ref (scalbn 1.0 !q0) in
      for i = !jz downto 0 do
        q.(i) <- !fw *. float_of_int iq.(i);
        fw := !fw *. 0x1p-24
      done;
      for i = !jz downto 0 do
        let fw = ref 0.0 in
        let k = ref 0 in
        while !k <= jp && !k <= !jz - i do
          fw := !fw +. (pio2_table.(!k) *. q.(i + !k));
          incr k
        done;
        fq.(!jz - i) <- !fw
      done;
      let fw = ref 0.0 in
      for i = !jz downto 0 do
        fw := !fw +. fq.(i)
      done;
      y.(0) <- (if !ih = 0 then !fw else -. !fw);
      fw := fq.(0) -. !fw;
      for i = 1 to !jz do
        fw := !fw +. fq.(i)
      done;
      y.(1) <- (if !ih = 0 then !fw else -. !fw);
      !n land 7
    end
  in
  recompute ()

(* ---- rem_pio2.zig -------------------------------------------------------- *)

let toint = 1.5 /. epsilon_float
let pio4 = 0x1.921fb54442d18p-1
let invpio2 = 6.36619772367581382433e-01
let pio2_1 = 1.57079632673412561417e+00
let pio2_1t = 6.07710050650619224932e-11
let pio2_2 = 6.07710050630396597660e-11
let pio2_2t = 2.02226624879595063154e-21
let pio2_3 = 2.02226624871116645580e-21
let pio2_3t = 8.47842766036889956997e-32

let medium ex x y =
  let fn = ref ((x *. invpio2) +. toint -. toint) in
  let n = ref (trunc_int !fn) in
  let r = ref (x -. (!fn *. pio2_1)) in
  let w = ref (!fn *. pio2_1t) in
  if !r -. !w < -.pio4 then begin
    decr n;
    fn := !fn -. 1.0;
    r := x -. (!fn *. pio2_1);
    w := !fn *. pio2_1t
  end
  else if !r -. !w > pio4 then begin
    incr n;
    fn := !fn +. 1.0;
    r := x -. (!fn *. pio2_1);
    w := !fn *. pio2_1t
  end;
  y.(0) <- !r -. !w;
  let exponent_of v = Int64.to_int (Int64.shift_right_logical (bits v) 52) land 0x7ff in
  if ex - exponent_of y.(0) > 16 then begin
    let t = !r in
    w := !fn *. pio2_2;
    r := t -. !w;
    w := (!fn *. pio2_2t) -. ((t -. !r) -. !w);
    y.(0) <- !r -. !w;
    if ex - exponent_of y.(0) > 49 then begin
      let t = !r in
      w := !fn *. pio2_3;
      r := t -. !w;
      w := (!fn *. pio2_3t) -. ((t -. !r) -. !w);
      y.(0) <- !r -. !w
    end
  end;
  y.(1) <- (!r -. y.(0)) -. !w;
  !n

let rem_pio2 x y =
  let ui = bits x in
  let sign = Int64.compare ui 0L < 0 in
  let ix = abs_high_word x in
  let ex = exponent_of_high_word ix in
  let near k =
    let kf = float_of_int k in
    if not sign then begin
      let z = x -. (kf *. pio2_1) in
      y.(0) <- z -. (kf *. pio2_1t);
      y.(1) <- (z -. y.(0)) -. (kf *. pio2_1t);
      k
    end
    else begin
      let z = x +. (kf *. pio2_1) in
      y.(0) <- z +. (kf *. pio2_1t);
      y.(1) <- (z -. y.(0)) +. (kf *. pio2_1t);
      -k
    end
  in
  if ix <= 0x400f6a7al then
    if Int32.logand ix 0xfffffl = 0x921fbl then medium ex x y else if ix <= 0x4002d97cl then near 1 else near 2
  else if ix <= 0x401c463bl then
    if ix <= 0x4015fdbcl then if ix = 0x4012d97cl then medium ex x y else near 3
    else if ix = 0x401921fbl then medium ex x y
    else near 4
  else if ix < 0x413921fbl then medium ex x y
  else if ix >= 0x7ff00000l then begin
    y.(0) <- x -. x;
    y.(1) <- y.(0);
    0
  end
  else begin
    let ui = Int64.logand ui (Int64.shift_right_logical (-1L) 12) in
    let ui = Int64.logor ui (Int64.shift_left (Int64.of_int (0x3ff + 23)) 52) in
    let z = ref (of_bits ui) in
    let tx = Array.make 3 0.0 in
    for i = 0 to 1 do
      tx.(i) <- float_of_int (trunc_int !z);
      z := (!z -. tx.(i)) *. 0x1p24
    done;
    tx.(2) <- !z;
    let i = ref 2 in
    while tx.(!i) = 0.0 do
      decr i
    done;
    let ty = Array.make 2 0.0 in
    let n = rem_pio2_large tx ty (ex - (0x3ff + 23)) (!i + 1) in
    if sign then begin
      y.(0) <- -.ty.(0);
      y.(1) <- -.ty.(1);
      -n
    end
    else begin
      y.(0) <- ty.(0);
      y.(1) <- ty.(1);
      n
    end
  end

(* ---- tan.zig ------------------------------------------------------------- *)

let sin x =
  let ix = abs_high_word x in
  if ix <= 0x3fe9_21fbl then if ix < 0x3e50_0000l then x else kernel_sin x 0.0 0
  else if ix >= 0x7ff0_0000l then x -. x
  else
    let y = Array.make 2 0.0 in
    let n = rem_pio2 x y in
    match n land 3 with
    | 0 -> kernel_sin y.(0) y.(1) 1
    | 1 -> kernel_cos y.(0) y.(1)
    | 2 -> -.kernel_sin y.(0) y.(1) 1
    | _ -> -.kernel_cos y.(0) y.(1)

let cos x =
  let ix = abs_high_word x in
  if ix <= 0x3fe9_21fbl then if ix < 0x3e46_a09el then 1.0 else kernel_cos x 0.0
  else if ix >= 0x7ff0_0000l then x -. x
  else
    let y = Array.make 2 0.0 in
    let n = rem_pio2 x y in
    match n land 3 with
    | 0 -> kernel_cos y.(0) y.(1)
    | 1 -> -.kernel_sin y.(0) y.(1) 1
    | 2 -> -.kernel_cos y.(0) y.(1)
    | _ -> kernel_sin y.(0) y.(1) 1

let tan x =
  let ix = abs_high_word x in
  if ix <= 0x3fe921fbl then if ix < 0x3e400000l then x else kernel_tan x 0.0 false
  else if ix >= 0x7ff00000l then x -. x
  else
    let y = Array.make 2 0.0 in
    let n = rem_pio2 x y in
    kernel_tan y.(0) y.(1) (n land 1 <> 0)
