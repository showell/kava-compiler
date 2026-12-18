(* The x86 lowering's IR: see ir.mli. *)

type integer = int
type boolean = int
type reference = int
type double = int

let integer_number (r : integer) = r
let boolean_number (r : boolean) = r
let reference_number (r : reference) = r
let double_number (r : double) = r

type label = int

type source = Register of integer | Immediate of int32

type arithmetic = Add | Subtract | Multiply

type bitwise = And | Or | Exclusive_or | Shift_left | Shift_right | Shift_right_unsigned

type comparison = Equal | Unequal | Less | Less_or_equal | Greater | Greater_or_equal | Below | Below_or_equal | Above | Above_or_equal

type word_bitwise = Word_and | Word_or | Word_shift_left | Word_shift_right | Word_shift_right_signed

type double_arithmetic = Double_add | Double_subtract | Double_multiply | Double_divide

(* An array's items as x86 lays them out (the X3 design's section 1): a
   word each (an i64, or a string's or an array's address), or a byte (a
   boolean, 0 or 1). *)
type item_layout = Word | Byte

let item_width = function Word -> 8 | Byte -> 1

type check =
  | Converted_outside of { value : integer; integer_type : Kava_integers.integer_type }
  | Converted_number_outside of { value : double; truncated : integer; integer_type : Kava_integers.integer_type }
  | Item_outside of { index : integer; array : reference; stored : bool }
  | Outside of integer * Kava_integers.integer_type
  | Product_outside of { product : integer; left : integer; right : source }
  | Zero of integer

type stub = { stub : int; message : string; value_after : string option; prints_number : bool; trap : Trap.t; writes : int }

let check_writes (check : check) : int =
  match check with Product_outside _ | Converted_number_outside _ -> 2 | Outside _ | Zero _ | Item_outside _ | Converted_outside _ -> 1

type register_class = Integer_class | Boolean_class | Reference_class | Double_class

type register = Integer_register of integer | Boolean_register of boolean | Reference_register of reference | Double_register of double

let register_number (r : register) = match r with Integer_register r | Boolean_register r | Reference_register r | Double_register r -> r

type instruction =
  | Integer_constant of integer * int64
  | Integer_move of integer * integer
  | Arithmetic of arithmetic * integer * integer * source
  | Negated of integer * integer
  | Bitwise of bitwise * integer * integer * source
  | Bit_not of integer * integer
  | Remainder of integer * integer * integer
  | Quotient of { destination : integer; dividend : integer; divisor : integer; floored : bool }
  | Absolute of integer * integer
  | Wrapped_product of integer * integer * source
  | Low_word of integer * integer
  | Integer_of_boolean of integer * boolean
  | Integer_select of { destination : integer; test : boolean; yes : integer; no : integer }
  | Compare of boolean * comparison * integer * source
  | Boolean_constant of boolean * bool
  | Boolean_move of boolean * boolean
  | Boolean_not of boolean * boolean
  | Boolean_and of boolean * boolean * boolean
  | Boolean_or of boolean * boolean * boolean
  | Boolean_equal of boolean * boolean * boolean
  | Boolean_select of { destination : boolean; test : boolean; yes : boolean; no : boolean }
  | Trap_if of check * stub
  | Print_integer of integer
  | Print_boolean of boolean
  | Print_text of string
  | Text_constant of reference * string
  | Reference_move of reference * reference
  | Print_string of reference
  | Concatenated of reference * reference * reference
  | Text_appended of reference * reference * reference
  | Integer_text of reference * integer
  | Boolean_text of reference * boolean
  | Text_length of integer * reference
  | Texts_equal of boolean * reference * reference
  | Text_order of integer * reference * reference
  | Reference_select of { destination : reference; test : boolean; yes : reference; no : reference }
  | Array_new of { destination : reference; count : int; layout : item_layout }
  | Array_length of integer * reference
  | Items_address of integer * reference
  | Item_load of { destination : register; items : integer; index : integer; layout : item_layout }
  | Item_store of { items : integer; index : integer; value : register; layout : item_layout }
  | Array_push of { array : reference; value : register; layout : item_layout }
  | Array_join of reference * reference * reference
  | Program_arguments of reference
  | Number_of_text of integer * reference
  | Text_slice of reference * reference * integer * integer
  | Parameter of register * int
  | Call of { callee : string; arguments : register list; result : register option }
  | Global_load of register * string
  | Global_store of string * register
  | Double_constant of double * int64
  | Double_move of double * double
  | Double_arithmetic of double_arithmetic * double * double * double
  | Double_negated of double * double
  | Double_compare of boolean * comparison * double * double
  | Double_truth of boolean * double
  | Double_of_integer of double * integer
  | Word_bitwise of word_bitwise * integer * integer * source
  | High_product of integer * integer * integer
  | Table_word of { destination : integer; label : string; index : integer; word : int }
  | Integer_of_double of integer * double
  | Double_bits of integer * double
  | Double_of_bits of double * integer
  | Double_sqrt of double * double
  | Double_remainder of double * double * double
  | Text_shared of reference
  | Text_dropped of reference

type terminator = Jump of label | Branch of boolean * label * label | Exit | Return of register option

type block = { label : label; depth : int; instructions : instruction list; terminator : terminator }

type graph = { blocks : block list; stubs : stub list; registers : int; doubles : double list }

(* The block being placed: its label, depth and instructions, newest first. *)
type open_block = { open_label : label; open_depth : int; mutable reversed : instruction list }

type t = {
  mutable next_register : int;
  mutable next_label : int;
  mutable placed : block list;  (* newest first *)
  mutable current : open_block option;
  mutable stubs : stub list;  (* newest first *)
  mutable next_stub : int;  (* the next stub's number: a count kept, never the list's length *)
  mutable doubles : double list;  (* the double class's registers, newest first *)
}

let create () = { next_register = 0; next_label = 0; placed = []; current = None; stubs = []; next_stub = 0; doubles = [] }

let fresh t =
  let r = t.next_register in
  t.next_register <- r + 1;
  r

let fresh_double t : double = let d = fresh t in t.doubles <- d :: t.doubles; d

let integer_variable t : integer = fresh t
let boolean_variable t : boolean = fresh t

let new_label t =
  let l = t.next_label in
  t.next_label <- l + 1;
  l

let place t label ~depth =
  (match t.current with Some b -> failwith (Printf.sprintf "x86 bug: block %d placed while block %d is open" label b.open_label) | None -> ());
  t.current <- Some { open_label = label; open_depth = depth; reversed = [] }

let terminate t terminator =
  match t.current with
  | Some b ->
      t.placed <- { label = b.open_label; depth = b.open_depth; instructions = List.rev b.reversed; terminator } :: t.placed;
      t.current <- None
  | None -> failwith "x86 bug: a terminator with no block open"

let is_open t : bool = t.current <> None

let add t i =
  match t.current with Some b -> b.reversed <- i :: b.reversed | None -> failwith "x86 bug: an instruction with no block open"

let destination t into = match into with Some d -> d | None -> fresh t

let constant ?into t n = let d = destination t into in add t (Integer_constant (d, n)); d
let move t d s = add t (Integer_move (d, s))
let arithmetic ?into t op a b = let d = destination t into in add t (Arithmetic (op, d, a, b)); d
let negated t a = let d = fresh t in add t (Negated (d, a)); d
let bitwise ?into t op a b = let d = destination t into in add t (Bitwise (op, d, a, b)); d
let bit_not t a = let d = fresh t in add t (Bit_not (d, a)); d
let remainder ?into t a b = let d = destination t into in add t (Remainder (d, a, b)); d
let integer_of_boolean t b = let d = fresh t in add t (Integer_of_boolean (d, b)); d
let integer_select t test ~yes ~no = let d = fresh t in add t (Integer_select { destination = d; test; yes; no }); d
let compare t op a b = let d = fresh t in add t (Compare (d, op, a, b)); d
let boolean_constant t v = let d = fresh t in add t (Boolean_constant (d, v)); d
let boolean_move t d s = add t (Boolean_move (d, s))
let boolean_not t a = let d = fresh t in add t (Boolean_not (d, a)); d
let boolean_and t a b = let d = fresh t in add t (Boolean_and (d, a, b)); d
let boolean_or t a b = let d = fresh t in add t (Boolean_or (d, a, b)); d
let boolean_equal t a b = let d = fresh t in add t (Boolean_equal (d, a, b)); d
let boolean_select t test ~yes ~no = let d = fresh t in add t (Boolean_select { destination = d; test; yes; no }); d

let stub_made ?value_after t trap message check =
  let prints_number = (match check with Converted_number_outside _ -> true | _ -> false) in
  let stub = { stub = t.next_stub; message; value_after; prints_number; trap; writes = check_writes check } in
  t.next_stub <- t.next_stub + 1;
  t.stubs <- stub :: t.stubs;
  stub

let trap_branch t census trap ~message check =
  Trap_census.recorded census trap Trap_census.Checked;
  let stub = stub_made t trap message check in
  add t (Trap_if (check, stub))

let converted_branch t census trap ~before ~after value integer_type =
  Trap_census.recorded census trap Trap_census.Checked;
  let check = Converted_outside { value; integer_type } in
  let stub = stub_made ~value_after:after t trap before check in
  add t (Trap_if (check, stub))

let converted_number t census trap ~before ~after value integer_type =
  Trap_census.recorded census trap Trap_census.Checked;
  let truncated = fresh t in
  add t (Integer_of_double (truncated, value));
  let check = Converted_number_outside { value; truncated; integer_type } in
  let stub = stub_made ~value_after:after t trap before check in
  add t (Trap_if (check, stub));
  truncated

let quotient ?into t ~floored a b = let d = destination t into in add t (Quotient { destination = d; dividend = a; divisor = b; floored }); d

let checked_quotient ?into t census trap ~floored ~(zero : string option) ~(overflow : string option) a b =
  Trap_census.recorded census trap Trap_census.Checked;
  let branch check message = add t (Trap_if (check, stub_made t trap message check)) in
  Option.iter (branch (Zero b)) zero;
  let d = quotient ?into t ~floored a b in
  Option.iter (branch (Outside (d, Kava_integers.I32))) overflow;
  d

let absolute t a = let d = fresh t in add t (Absolute (d, a)); d
let wrapped_product t a b = let d = fresh t in add t (Wrapped_product (d, a, b)); d
let low_word t a = let d = fresh t in add t (Low_word (d, a)); d

let checked_product ?into t census trap ~message left right =
  let product = destination t into in
  trap_branch t census trap ~message (Product_outside { product; left; right });
  product

let print_integer t r = add t (Print_integer r)
let print_boolean t r = add t (Print_boolean r)
let print_text t s = add t (Print_text s)
let reference_variable t : reference = fresh t
let text_constant t s = let d = fresh t in add t (Text_constant (d, s)); d
let reference_move t d s = add t (Reference_move (d, s))
let print_string t r = add t (Print_string r)
let of_class_fresh t (c : register_class) : register =
  match c with
  | Integer_class -> Integer_register (fresh t) | Boolean_class -> Boolean_register (fresh t) | Reference_class -> Reference_register (fresh t)
  | Double_class -> Double_register (fresh_double t)
let concatenated t a b = let d = fresh t in add t (Concatenated (d, a, b)); d
let text_appended t s x = let d = fresh t in add t (Text_appended (d, s, x)); d
let integer_text t a = let d = fresh t in add t (Integer_text (d, a)); d
let boolean_text t a = let d = fresh t in add t (Boolean_text (d, a)); d
let text_length t a = let d = fresh t in add t (Text_length (d, a)); d
let texts_equal t a b = let d = fresh t in add t (Texts_equal (d, a, b)); d
let text_order t a b = let d = fresh t in add t (Text_order (d, a, b)); d
let reference_select t test ~yes ~no = let d = fresh t in add t (Reference_select { destination = d; test; yes; no }); d
let array_new t ~count layout = let d = fresh t in add t (Array_new { destination = d; count; layout }); d
let array_length t a = let d = fresh t in add t (Array_length (d, a)); d
let items_address t a = let d = fresh t in add t (Items_address (d, a)); d
let item_load t c items i layout = let d = of_class_fresh t c in add t (Item_load { destination = d; items; index = i; layout }); d
let item_store t items i v layout = add t (Item_store { items; index = i; value = v; layout })
let array_push t a v layout = add t (Array_push { array = a; value = v; layout })
let array_join t a s = let d = fresh t in add t (Array_join (d, a, s)); d
let program_arguments t = let d = fresh t in add t (Program_arguments d); d
let number_of_text t s = let d = fresh t in add t (Number_of_text (d, s)); d
let text_slice t s a b = let d = fresh t in add t (Text_slice (d, s, a, b)); d
let of_class t (c : register_class) : register =
  match c with
  | Integer_class -> Integer_register (fresh t) | Boolean_class -> Boolean_register (fresh t) | Reference_class -> Reference_register (fresh t)
  | Double_class -> Double_register (fresh_double t)
let parameter t c index = let d = of_class t c in add t (Parameter (d, index)); d
let call t callee arguments ~result =
  let result = Option.map (of_class t) result in
  add t (Call { callee; arguments; result });
  result
let global_load t c label = let d = of_class t c in add t (Global_load (d, label)); d
let global_store t label r = add t (Global_store (label, r))

let double_variable t = fresh_double t
let double_constant t (f : Float.t) = let d = fresh_double t in add t (Double_constant (d, Int64.bits_of_float f)); d
let double_move t d s = add t (Double_move (d, s))
let double_arithmetic t op a b = let d = fresh_double t in add t (Double_arithmetic (op, d, a, b)); d
let double_negated t a = let d = fresh_double t in add t (Double_negated (d, a)); d
let double_compare t op a b = let d = fresh t in add t (Double_compare (d, op, a, b)); d
let double_truth t a = let d = fresh t in add t (Double_truth (d, a)); d
let double_of_integer t a = let d = fresh_double t in add t (Double_of_integer (d, a)); d

let word_bitwise ?into t op a b = let d = destination t into in add t (Word_bitwise (op, d, a, b)); d
let high_product t a b = let d = fresh t in add t (High_product (d, a, b)); d
let table_word t ~label ~index ~word = let d = fresh t in add t (Table_word { destination = d; label; index; word }); d
let integer_of_double t a = let d = fresh t in add t (Integer_of_double (d, a)); d
let double_bits t a = let d = fresh t in add t (Double_bits (d, a)); d
let double_of_bits t a = let d = fresh_double t in add t (Double_of_bits (d, a)); d
let double_sqrt t a = let d = fresh_double t in add t (Double_sqrt (d, a)); d
let text_shared t s = add t (Text_shared s)
let text_dropped t s = add t (Text_dropped s)
let double_remainder t a b = let d = fresh_double t in add t (Double_remainder (d, a, b)); d

let finished t =
  (match t.current with Some b -> failwith (Printf.sprintf "x86 bug: block %d left open" b.open_label) | None -> ());
  { blocks = List.rev t.placed; stubs = List.rev t.stubs; registers = t.next_register; doubles = t.doubles }
