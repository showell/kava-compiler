open Ir

let undefined_word = 0xFFF9000000000000L
let null_word = 0xFFFA000000000000L
let false_word = 0xFFFB000000000000L
let true_word = 0xFFFB000000000001L
let string_tag = 0xFFFC000000000000L
let string_tag_top = 0xFFFC
let pointer_mask = 0x0000FFFFFFFFFFFFL
let canonical_nan = 0x7FF8000000000000L
let negative_zero = Int64.min_int

let number_name = "rt.dyn_number"
let truth_name = "rt.dyn_truth"
let text_name = "rt.dyn_text"
let printed_name = "rt.dyn_printed"
let add_name = "rt.dyn_add"
let equal_name = "rt.dyn_equal"
let less_name = "rt.dyn_less"
let less_or_equal_name = "rt.dyn_less_or_equal"

let arithmetic_name (op : double_arithmetic) =
  match op with Double_add -> add_name | Double_subtract -> "rt.dyn_subtract" | Double_multiply -> "rt.dyn_multiply" | Double_divide -> "rt.dyn_divide"

let remainder_name = "rt.dyn_remainder"
let type_of_name = "rt.dyn_type_of"
let shared_name = "rt.dyn_shared"
let dropped_name = "rt.dyn_dropped"

let box_number t d = integer_select t (double_compare t Unequal d d) ~yes:(constant t canonical_nan) ~no:(double_bits t d)
let box_boolean t b = word_bitwise t Word_or (integer_of_boolean t b) (Register (constant t false_word))
let box_text t r = word_bitwise t Word_or (word_of_reference t r) (Register (constant t string_tag))
let tagged_number t w = compare t Below w (Register (constant t undefined_word))
let tagged_boolean t w = compare t Equal (word_bitwise t Word_and w (Register (constant t (-2L)))) (Register (constant t false_word))
let tagged_string t w = compare t Equal (word_bitwise t Word_shift_right w (Immediate 48l)) (Immediate (Int32.of_int string_tag_top))
let payload_text t w = reference_of_word t (word_bitwise t Word_and w (Register (constant t pointer_mask)))

let called t name arguments (c : register_class) : register =
  match call t name arguments ~result:(Some c) with Some r -> r | None -> failwith ("x86 bug: " ^ name ^ " with no result")

let number_value t w = match called t number_name [ Integer_register w ] Double_class with Double_register d -> d | _ -> failwith "x86 bug: rt.dyn_number's class"
let text_made t w = match called t text_name [ Integer_register w ] Reference_class with Reference_register r -> r | _ -> failwith "x86 bug: rt.dyn_text's class"

type shape = { t : Ir.t; finished : label; place : label -> unit; branch : boolean -> label * label; jump : unit -> unit }

let shaped (parameters : register_class list) (body : shape -> register list -> register) : Ir.graph =
  let t = Ir.create () in
  let place l = Ir.place t l ~depth:0 in
  place (Ir.new_label t);
  let given = Long_lists.mapi (fun i c -> Ir.parameter t c i) parameters in
  let finished = Ir.new_label t in
  let branch c =
    let yes = Ir.new_label t and no = Ir.new_label t in
    Ir.terminate t (Branch (c, yes, no));
    (yes, no)
  in
  let s = { t; finished; place; branch; jump = (fun () -> Ir.terminate t (Jump finished)) } in
  let result = body s given in
  place finished;
  Ir.terminate t (Return (Some result));
  Ir.finished t

let word (r : register) = match r with Integer_register w -> w | _ -> failwith "x86 bug: a dynamic routine's word"

let number_graph () =
  shaped [ Integer_class ] (fun s given ->
      let t = s.t and w = word (List.hd given) in
      let result = double_variable t in
      let number, other = s.branch (tagged_number t w) in
      s.place number;
      double_move t result (double_of_bits t w);
      s.jump ();
      s.place other;
      let text, scalar = s.branch (tagged_string t w) in
      s.place text;
      double_move t result (Text_number.read t (payload_text t w));
      s.jump ();
      s.place scalar;
      let undefined, rest = s.branch (compare t Equal w (Register (constant t undefined_word))) in
      s.place undefined;
      double_move t result (double_constant t Float.nan);
      s.jump ();
      s.place rest;
      double_move t result (double_of_integer t (integer_of_boolean t (compare t Equal w (Register (constant t true_word)))));
      s.jump ();
      Double_register result)

let truth_graph () =
  shaped [ Integer_class ] (fun s given ->
      let t = s.t and w = word (List.hd given) in
      let result = boolean_variable t in
      let number, other = s.branch (tagged_number t w) in
      s.place number;
      boolean_move t result (double_truth t (double_of_bits t w));
      s.jump ();
      s.place other;
      let text, scalar = s.branch (tagged_string t w) in
      s.place text;
      boolean_move t result (compare t Unequal (text_length t (payload_text t w)) (Immediate 0l));
      s.jump ();
      s.place scalar;
      boolean_move t result (compare t Equal w (Register (constant t true_word)));
      s.jump ();
      Boolean_register result)

let text_graph () =
  shaped [ Integer_class ] (fun s given ->
      let t = s.t and w = word (List.hd given) in
      let result = reference_variable t in
      let number, other = s.branch (tagged_number t w) in
      s.place number;
      (match call t Number_text.name [ Double_register (double_of_bits t w) ] ~result:(Some Reference_class) with
       | Some (Reference_register r) -> reference_move t result r
       | _ -> failwith "x86 bug: rt.number_text with no string");
      s.jump ();
      s.place other;
      let text, scalar = s.branch (tagged_string t w) in
      s.place text;
      let r = payload_text t w in
      text_shared t r;
      reference_move t result r;
      s.jump ();
      s.place scalar;
      let named word text =
        let yes, no = s.branch (compare t Equal w (Register (constant t word))) in
        s.place yes;
        reference_move t result (text_constant t text);
        s.jump ();
        s.place no
      in
      named undefined_word "undefined";
      named null_word "null";
      reference_move t result (boolean_text t (compare t Equal w (Register (constant t true_word))));
      s.jump ();
      Reference_register result)

let printed_graph () =
  shaped [ Integer_class ] (fun s given ->
      let t = s.t and w = word (List.hd given) in
      let result = reference_variable t in
      let zero, other = s.branch (compare t Equal w (Register (constant t negative_zero))) in
      s.place zero;
      reference_move t result (text_constant t "-0");
      s.jump ();
      s.place other;
      reference_move t result (text_made t w);
      s.jump ();
      Reference_register result)

let arithmetic_graph (op : double_arithmetic) () =
  shaped [ Integer_class; Integer_class ] (fun s given ->
      let t = s.t in
      let a = word (List.nth given 0) and b = word (List.nth given 1) in
      let result = integer_variable t in
      let numbers () =
        let x = number_value t a in
        move t result (box_number t (double_arithmetic t op x (number_value t b)))
      in
      (match op with
       | Double_add ->
           let text, numeric = s.branch (boolean_or t (tagged_string t a) (tagged_string t b)) in
           s.place text;
           let x = text_made t a in
           let y = text_made t b in
           let joined = concatenated t x y in
           text_dropped t x;
           text_dropped t y;
           move t result (box_text t joined);
           s.jump ();
           s.place numeric;
           numbers ()
       | _ -> numbers ());
      s.jump ();
      Integer_register result)

let remainder_graph () =
  shaped [ Integer_class; Integer_class ] (fun s given ->
      let t = s.t in
      let a = word (List.nth given 0) and b = word (List.nth given 1) in
      let x = number_value t a in
      let result = box_number t (double_remainder t x (number_value t b)) in
      s.jump ();
      Integer_register result)

let equal_graph () =
  shaped [ Integer_class; Integer_class ] (fun s given ->
      let t = s.t in
      let a = word (List.nth given 0) and b = word (List.nth given 1) in
      let result = boolean_variable t in
      let numbers, other = s.branch (boolean_and t (tagged_number t a) (tagged_number t b)) in
      s.place numbers;
      boolean_move t result (double_compare t Equal (double_of_bits t a) (double_of_bits t b));
      s.jump ();
      s.place other;
      let texts, rest = s.branch (boolean_and t (tagged_string t a) (tagged_string t b)) in
      s.place texts;
      boolean_move t result (texts_equal t (payload_text t a) (payload_text t b));
      s.jump ();
      s.place rest;
      boolean_move t result (compare t Equal a (Register b));
      s.jump ();
      Boolean_register result)

let ordered_graph (op : comparison) () =
  shaped [ Integer_class; Integer_class ] (fun s given ->
      let t = s.t in
      let a = word (List.nth given 0) and b = word (List.nth given 1) in
      let result = boolean_variable t in
      let texts, numbers = s.branch (boolean_and t (tagged_string t a) (tagged_string t b)) in
      s.place texts;
      boolean_move t result (compare t op (text_order t (payload_text t a) (payload_text t b)) (Immediate 0l));
      s.jump ();
      s.place numbers;
      let x = number_value t a in
      boolean_move t result (double_compare t op x (number_value t b));
      s.jump ();
      Boolean_register result)

let type_of_graph () =
  shaped [ Integer_class ] (fun s given ->
      let t = s.t and w = word (List.hd given) in
      let result = reference_variable t in
      let named test text =
        let yes, no = s.branch test in
        s.place yes;
        reference_move t result (text_constant t text);
        s.jump ();
        s.place no
      in
      named (tagged_number t w) "number";
      named (tagged_string t w) "string";
      named (compare t Equal w (Register (constant t undefined_word))) "undefined";
      named (compare t Equal w (Register (constant t null_word))) "object";
      reference_move t result (text_constant t "boolean");
      s.jump ();
      Reference_register result)

let counted_graph (counted : Ir.t -> Ir.reference -> unit) () =
  shaped [ Integer_class ] (fun s given ->
      let t = s.t and w = word (List.hd given) in
      let text, other = s.branch (tagged_string t w) in
      s.place text;
      counted t (payload_text t w);
      s.jump ();
      s.place other;
      s.jump ();
      Integer_register w)

let routines : (string * (unit -> Ir.graph)) list =
  [
    (number_name, number_graph); (truth_name, truth_graph); (text_name, text_graph); (printed_name, printed_graph);
    (add_name, arithmetic_graph Double_add); (arithmetic_name Double_subtract, arithmetic_graph Double_subtract);
    (arithmetic_name Double_multiply, arithmetic_graph Double_multiply); (arithmetic_name Double_divide, arithmetic_graph Double_divide);
    (remainder_name, remainder_graph); (equal_name, equal_graph); (less_name, ordered_graph Less); (less_or_equal_name, ordered_graph Less_or_equal);
    (type_of_name, type_of_graph); (shared_name, counted_graph text_shared); (dropped_name, counted_graph text_dropped);
  ]
