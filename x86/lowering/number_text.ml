(* rt.number_text: a number's text exactly as JavaScript's
   Number::toString (radix 10) writes it (the X3 design's step 8), an IR
   graph compiled as a function by Select and Allocate: NaN and Infinity
   their texts, 0 and -0 "0", a minus sign, an integer below 2^53 its
   integer's digits (rt.integer_text), any other the shortest digits that
   read back as the same double, then ECMA-262's layout (the integer's
   digits and zeros up to 21 digits, a point inside them, "0.000..." down to
   1e-6, past those the exponent form, `1e+21`, `1.5e-7`). console.log's
   "-0" is its caller's (Walk). The digits are Raffaello Giulietti's
   Schubfach with JavaScript's two changes, ported step for step from
   wasm's Number_shortest (the JDK's DoubleToDecimal.toDecimal), each
   64-by-128-bit product one `mul`; its powers of ten are number_table's,
   which the executable carries as [table_label]'s data when the routine
   is called. Its one parameter, a double, arrives as its 64 bits in rdi
   (x86's convention for a double, Select); its result is a new string. *)

open Ir

let name = "rt.number_text"
let table_label = "rt.number_table"

(* The table's bytes: each entry's high word, then its low one. *)
let table_data =
  let b = Buffer.create (16 * Array.length Number_table.entries) in
  Array.iter (fun (high, low) -> Buffer.add_int64_le b high; Buffer.add_int64_le b low) Number_table.entries;
  Assembly.[ Align 8; Label table_label; Data (Buffer.contents b) ]

let hidden_bit = 0x10000000000000L
let fraction_mask = 0xFFFFFFFFFFFFFL
let least_binary_exponent = -1074
let exponent_bias_and_bits = 1075
let log10_pow2 = 661971961083L
let log10_three_quarters = 274743187321L
let log2_pow10 = 913124641741L
let tenth = 1844674407370955168L
let low_63 = Int64.max_int
let infinity_bits = 0x7FF0000000000000L
let integer_digits_most = 21
let point_least = -6

let graph () : Ir.graph =
  let t = Ir.create () in
  let depth = 0 in
  let label () = Ir.new_label t in
  let place l = Ir.place t l ~depth in
  let jump l = Ir.terminate t (Jump l) in
  let branch c yes no = Ir.terminate t (Branch (c, yes, no)) in
  (* [c] decides which of two blocks runs, both then going on. *)
  let either c ~yes ~no =
    let y = label () and n = label () and after = label () in
    branch c y n;
    place y; yes (); jump after;
    place n; no (); jump after;
    place after
  in
  let word n = Ir.constant t n in
  let imm n = Immediate (Int32.of_int n) in
  let reg r = Register r in
  let set v x = Ir.move t v x in
  let text_set r s = Ir.reference_move t r s in
  let concat a b = Ir.concatenated t a b in
  let text s = Ir.text_constant t s in
  (* [a] and [b] joined, each then dropped: a new string of this routine's
     with no other use, or a constant, which a drop skips (Runtime's
     rt.text_dropped). *)
  let joined a b =
    let d = concat a b in
    Ir.text_dropped t a;
    Ir.text_dropped t b;
    d
  in
  (* rop(g1, g0, cp): g cp / 2^127 rounded to odd, g = g1 2^63 + g0. *)
  let rounded_product g1 g0 cp =
    let x1 = Ir.high_product t g0 cp in
    let y0 = Ir.arithmetic t Multiply g1 (reg cp) in
    let y1 = Ir.high_product t g1 cp in
    let z = Ir.arithmetic t Add (Ir.word_bitwise t Word_shift_right y0 (imm 1)) (reg x1) in
    let vbp = Ir.arithmetic t Add y1 (reg (Ir.word_bitwise t Word_shift_right z (imm 63))) in
    let low = word low_63 in
    let carry = Ir.word_bitwise t Word_shift_right (Ir.arithmetic t Add (Ir.word_bitwise t Word_and z (reg low)) (reg low)) (imm 63) in
    Ir.word_bitwise t Word_or vbp (reg carry)
  in
  (* Whether below and above lie in the interval: (lower + odd) <= 4 below
     and 4 above + odd <= upper, unsigned. *)
  let inside ~scaled_lower ~scaled_upper ~odd below above =
    let below_inside = Ir.compare t Below_or_equal (Ir.arithmetic t Add scaled_lower (reg odd)) (reg (Ir.word_bitwise t Word_shift_left below (imm 2))) in
    let above_inside = Ir.compare t Below_or_equal (Ir.arithmetic t Add (Ir.word_bitwise t Word_shift_left above (imm 2)) (reg odd)) (reg scaled_upper) in
    (below_inside, above_inside)
  in
  (* The JDK's toDecimal(q, c, 0): the digits into [digits], their decimal
     exponent into [exponent], then a jump to [ready]. *)
  let shortest q c ~digits ~exponent ~ready =
    let odd = Ir.word_bitwise t Word_and c (imm 1) in
    let middle = Ir.word_bitwise t Word_shift_left c (imm 2) in
    let upper = Ir.arithmetic t Add middle (imm 2) in
    let lower = Ir.integer_variable t in
    either
      (Ir.boolean_or t (Ir.compare t Unequal c (reg (word hidden_bit))) (Ir.compare t Equal q (imm least_binary_exponent)))
      ~yes:(fun () ->
        set lower (Ir.arithmetic t Subtract middle (imm 2));
        set exponent (Ir.word_bitwise t Word_shift_right_signed (Ir.arithmetic t Multiply q (reg (word log10_pow2))) (imm 41)))
      ~no:(fun () ->
        set lower (Ir.arithmetic t Subtract middle (imm 1));
        let scaled = Ir.arithmetic t Subtract (Ir.arithmetic t Multiply q (reg (word log10_pow2))) (reg (word log10_three_quarters)) in
        set exponent (Ir.word_bitwise t Word_shift_right_signed scaled (imm 41)));
    let k = exponent in
    let flog2 = Ir.word_bitwise t Word_shift_right_signed (Ir.arithmetic t Multiply (Ir.negated t k) (reg (word log2_pow10))) (imm 38) in
    let shift = Ir.arithmetic t Add (Ir.arithmetic t Add q (reg flog2)) (imm 2) in
    let index = Ir.arithmetic t Subtract k (imm Number_table.first_exponent) in
    let g1 = Ir.table_word t ~label:table_label ~index ~word:0 and g0 = Ir.table_word t ~label:table_label ~index ~word:1 in
    let scaled bound = rounded_product g1 g0 (Ir.word_bitwise t Word_shift_left bound (reg shift)) in
    let scaled_middle = scaled middle in
    let scaled_lower = scaled lower in
    let scaled_upper = scaled upper in
    let s = Ir.word_bitwise t Word_shift_right scaled_middle (imm 2) in
    (* The one candidate inside, when only one is: chosen, then ready. *)
    let chosen below above =
      let below_inside, above_inside = inside ~scaled_lower ~scaled_upper ~odd below above in
      let one = Ir.boolean_not t (Ir.boolean_equal t below_inside above_inside) in
      let take = label () and next = label () in
      branch one take next;
      place take;
      set digits (Ir.integer_select t below_inside ~yes:below ~no:above);
      jump ready;
      place next
    in
    let at_least_ten = Ir.compare t Above_or_equal s (imm 10) in
    let shorter = label () and same_length = label () in
    branch at_least_ten shorter same_length;
    place shorter;
    let below = Ir.arithmetic t Multiply (Ir.high_product t s (word tenth)) (imm 10) in
    chosen below (Ir.arithmetic t Add below (imm 10));
    jump same_length;
    place same_length;
    let above = Ir.arithmetic t Add s (imm 1) in
    chosen s above;
    (* Both inside: the closer, the even one on a tie. *)
    let distance = Ir.arithmetic t Subtract scaled_middle (reg (Ir.word_bitwise t Word_shift_left (Ir.arithmetic t Add s (reg above)) (imm 1))) in
    let s_even = Ir.compare t Equal (Ir.word_bitwise t Word_and s (imm 1)) (imm 0) in
    let lower_one = Ir.boolean_or t (Ir.compare t Less distance (imm 0)) (Ir.boolean_and t (Ir.compare t Equal distance (imm 0)) s_even) in
    set digits (Ir.integer_select t lower_one ~yes:s ~no:above);
    jump ready
  in
  (* [count] zeros, a new string. *)
  let zeros count =
    let z = Ir.reference_variable t and left = Ir.integer_variable t in
    text_set z (text "");
    set left count;
    let top = label () and body = label () and out = label () in
    jump top;
    place top;
    branch (Ir.compare t Greater left (imm 0)) body out;
    place body;
    text_set z (joined z (text "0"));
    ignore (Ir.arithmetic ~into:left t Subtract left (imm 1));
    jump top;
    place out;
    z
  in
  (* ECMA-262's layout of digits * 10^exponent into [into]: the trailing
     zeros into the exponent, then by the point's place n. *)
  let layout digits exponent ~into =
    let ten = word 10L in
    let top = label () and trim = label () and trimmed = label () in
    jump top;
    place top;
    branch (Ir.compare t Equal (Ir.remainder t digits ten) (imm 0)) trim trimmed;
    place trim;
    ignore (Ir.quotient ~into:digits t ~floored:false digits ten);
    ignore (Ir.arithmetic ~into:exponent t Add exponent (imm 1));
    jump top;
    place trimmed;
    let s = Ir.integer_text t digits in
    let k = Ir.text_length t s in
    let n = Ir.arithmetic t Add exponent (reg k) in
    let finish = label () in
    let case test body ~otherwise =
      let yes = label () in
      branch test yes otherwise;
      place yes;
      text_set into (body ());
      jump finish;
      place otherwise
    in
    let n_most = Ir.compare t Less_or_equal n (imm integer_digits_most) in
    case (Ir.boolean_and t (Ir.compare t Less_or_equal k (reg n)) n_most)
      (fun () ->
        let z = zeros (Ir.arithmetic t Subtract n (reg k)) in
        let d = concat s z in
        Ir.text_dropped t z;
        d)
      ~otherwise:(label ());
    case (Ir.boolean_and t (Ir.compare t Greater n (imm 0)) n_most)
      (fun () -> joined (joined (Ir.text_slice t s (word 0L) n) (text ".")) (Ir.text_slice t s n k))
      ~otherwise:(label ());
    case (Ir.boolean_and t (Ir.compare t Greater n (imm point_least)) (Ir.compare t Less_or_equal n (imm 0)))
      (fun () ->
        let z = joined (text "0.") (zeros (Ir.negated t n)) in
        let d = concat z s in
        Ir.text_dropped t z;
        d)
      ~otherwise:(label ());
    let e = Ir.arithmetic t Subtract n (imm 1) in
    let sign = Ir.reference_select t (Ir.compare t Greater_or_equal e (imm 0)) ~yes:(text "e+") ~no:(text "e-") in
    let tail = joined sign (Ir.integer_text t (Ir.absolute t e)) in
    either (Ir.compare t Equal k (imm 1))
      ~yes:(fun () ->
        text_set into (concat s tail);
        Ir.text_dropped t tail)
      ~no:(fun () -> text_set into (joined (joined (joined (Ir.text_slice t s (word 0L) (word 1L)) (text ".")) (Ir.text_slice t s (word 1L) k)) tail));
    jump finish;
    place finish;
    (* The digits' text, each path's last use behind it. *)
    Ir.text_dropped t s
  in
  place (label ());
  let x = match Ir.parameter t Double_class 0 with Double_register x -> x | _ -> failwith "x86 bug: number_text's parameter" in
  let result = Ir.reference_variable t in
  let finished = label () in
  let special test s ~otherwise =
    let yes = label () in
    branch test yes otherwise;
    place yes;
    text_set result (text s);
    jump finished;
    place otherwise
  in
  special (Ir.double_compare t Unequal x x) "NaN" ~otherwise:(label ());
  let bits = Ir.double_bits t x in
  special (Ir.compare t Equal (Ir.word_bitwise t Word_shift_left bits (imm 1)) (imm 0)) "0" ~otherwise:(label ());
  (* The sign, then the magnitude's text into [body]. *)
  let negative = Ir.compare t Less bits (imm 0) in
  let magnitude = Ir.double_variable t in
  either negative ~yes:(fun () -> Ir.double_move t magnitude (Ir.double_negated t x)) ~no:(fun () -> Ir.double_move t magnitude x);
  let body = Ir.reference_variable t in
  let signed = label () in
  let magnitude_bits = Ir.double_bits t magnitude in
  let finite = label () in
  let infinite = label () in
  branch (Ir.compare t Equal magnitude_bits (reg (word infinity_bits))) infinite finite;
  place infinite;
  text_set body (text "Infinity");
  jump signed;
  place finite;
  (* An integer below 2^53: its integer's digits. *)
  let general = label () and small = label () and integral = label () in
  branch (Ir.double_compare t Less magnitude (Ir.double_constant t 9007199254740992.0)) small general;
  place small;
  let n = Ir.integer_of_double t magnitude in
  branch (Ir.double_compare t Equal (Ir.double_of_integer t n) magnitude) integral general;
  place integral;
  text_set body (Ir.integer_text t n);
  jump signed;
  place general;
  let biased = Ir.word_bitwise t Word_shift_right magnitude_bits (imm 52) in
  let fraction = Ir.word_bitwise t Word_and magnitude_bits (reg (word fraction_mask)) in
  let q = Ir.integer_variable t and c = Ir.integer_variable t in
  either (Ir.compare t Equal biased (imm 0))
    ~yes:(fun () -> ignore (Ir.constant ~into:q t (Int64.of_int least_binary_exponent)); set c fraction)
    ~no:(fun () ->
      set q (Ir.arithmetic t Subtract biased (imm exponent_bias_and_bits));
      set c (Ir.word_bitwise t Word_or fraction (reg (word hidden_bit))));
  let digits = Ir.integer_variable t and exponent = Ir.integer_variable t in
  let ready = label () in
  shortest q c ~digits ~exponent ~ready;
  place ready;
  layout digits exponent ~into:body;
  jump signed;
  place signed;
  either negative ~yes:(fun () -> text_set result (joined (text "-") body)) ~no:(fun () -> text_set result body);
  jump finished;
  place finished;
  Ir.terminate t (Return (Some (Reference_register result)));
  Ir.finished t
