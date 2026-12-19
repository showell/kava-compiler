type integer
type boolean

type reference

type double

val integer_number : integer -> int
val boolean_number : boolean -> int
val reference_number : reference -> int
val double_number : double -> int

type label = int

type source = Register of integer | Immediate of int32

type arithmetic = Add | Subtract | Multiply

type bitwise = And | Or | Exclusive_or | Shift_left | Shift_right | Shift_right_unsigned

type comparison = Equal | Unequal | Less | Less_or_equal | Greater | Greater_or_equal | Below | Below_or_equal | Above | Above_or_equal

type word_bitwise = Word_and | Word_or | Word_shift_left | Word_shift_right | Word_shift_right_signed

type double_arithmetic = Double_add | Double_subtract | Double_multiply | Double_divide

type item_layout = Word | Byte

val item_width : item_layout -> int

type check =
  | Converted_outside of { value : integer; integer_type : Kava_integers.integer_type }
  | Converted_number_outside of { value : double; truncated : integer; integer_type : Kava_integers.integer_type }
  | Item_outside of { index : integer; array : reference; stored : bool }
  | Outside of integer * Kava_integers.integer_type
  | Product_outside of { product : integer; left : integer; right : source }
  | Zero of integer

type stub = { stub : int; message : string; value_after : string option; prints_number : bool; trap : Trap.t; writes : int }

val check_writes : check -> int

type register_class = Integer_class | Boolean_class | Reference_class | Double_class

type register = Integer_register of integer | Boolean_register of boolean | Reference_register of reference | Double_register of double

val register_number : register -> int

type instruction = private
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
  | Text_constant of reference * string
  | Reference_move of reference * reference
  | Print_line of reference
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
  | Double_single of double * double
  | Double_of_text of double * reference
  | Word_of_reference of integer * reference
  | Reference_of_word of reference * integer
  | Double_remainder of double * double * double
  | Text_shared of reference
  | Text_dropped of reference

type terminator =
  | Jump of label
  | Branch of boolean * label * label
  | Exit
  | Return of register option

type block = { label : label; depth : int; instructions : instruction list; terminator : terminator }

type graph = { blocks : block list; stubs : stub list; registers : int; doubles : double list  }

type t

val create : unit -> t

val integer_variable : t -> integer

val boolean_variable : t -> boolean

val new_label : t -> label

val place : t -> label -> depth:int -> unit

val terminate : t -> terminator -> unit

val is_open : t -> bool

val constant : ?into:integer -> t -> int64 -> integer
val move : t -> integer -> integer -> unit
val arithmetic : ?into:integer -> t -> arithmetic -> integer -> source -> integer
val negated : t -> integer -> integer
val bitwise : ?into:integer -> t -> bitwise -> integer -> source -> integer
val bit_not : t -> integer -> integer
val remainder : ?into:integer -> t -> integer -> integer -> integer
val integer_of_boolean : t -> boolean -> integer
val integer_select : t -> boolean -> yes:integer -> no:integer -> integer
val compare : t -> comparison -> integer -> source -> boolean
val boolean_constant : t -> bool -> boolean
val boolean_move : t -> boolean -> boolean -> unit
val boolean_not : t -> boolean -> boolean
val boolean_and : t -> boolean -> boolean -> boolean
val boolean_or : t -> boolean -> boolean -> boolean
val boolean_equal : t -> boolean -> boolean -> boolean
val boolean_select : t -> boolean -> yes:boolean -> no:boolean -> boolean

val checked_product : ?into:integer -> t -> Trap_census.census -> Trap.t -> message:string -> integer -> source -> integer

val checked_quotient :
  ?into:integer -> t -> Trap_census.census -> Trap.t -> floored:bool -> zero:string option -> overflow:string option -> integer -> integer -> integer

val quotient : ?into:integer -> t -> floored:bool -> integer -> integer -> integer

val absolute : t -> integer -> integer
val wrapped_product : t -> integer -> source -> integer
val low_word : t -> integer -> integer

val trap_branch : t -> Trap_census.census -> Trap.t -> message:string -> check -> unit

val converted_number : t -> Trap_census.census -> Trap.t -> before:string -> after:string -> double -> Kava_integers.integer_type -> integer

val converted_branch : t -> Trap_census.census -> Trap.t -> before:string -> after:string -> integer -> Kava_integers.integer_type -> unit


val reference_variable : t -> reference

val text_constant : t -> string -> reference

val reference_move : t -> reference -> reference -> unit
val print_line : t -> reference -> unit

val concatenated : t -> reference -> reference -> reference
val text_appended : t -> reference -> reference -> reference
val integer_text : t -> integer -> reference
val boolean_text : t -> boolean -> reference
val text_length : t -> reference -> integer
val texts_equal : t -> reference -> reference -> boolean
val text_order : t -> reference -> reference -> integer
val reference_select : t -> boolean -> yes:reference -> no:reference -> reference

val array_new : t -> count:int -> item_layout -> reference
val array_length : t -> reference -> integer
val items_address : t -> reference -> integer
val item_load : t -> register_class -> integer -> integer -> item_layout -> register
val item_store : t -> integer -> integer -> register -> item_layout -> unit
val array_push : t -> reference -> register -> item_layout -> unit
val array_join : t -> reference -> reference -> reference
val program_arguments : t -> reference
val number_of_text : t -> reference -> integer
val text_slice : t -> reference -> integer -> integer -> reference

val parameter : t -> register_class -> int -> register

val call : t -> string -> register list -> result:register_class option -> register option

val global_load : t -> register_class -> string -> register
val global_store : t -> string -> register -> unit

val double_variable : t -> double
val double_constant : t -> Float.t -> double
val double_move : t -> double -> double -> unit
val double_arithmetic : t -> double_arithmetic -> double -> double -> double
val double_negated : t -> double -> double
val double_compare : t -> comparison -> double -> double -> boolean
val double_truth : t -> double -> boolean
val double_of_integer : t -> integer -> double

val word_bitwise : ?into:integer -> t -> word_bitwise -> integer -> source -> integer
val high_product : t -> integer -> integer -> integer
val table_word : t -> label:string -> index:integer -> word:int -> integer
val integer_of_double : t -> double -> integer
val double_bits : t -> double -> integer
val double_of_bits : t -> integer -> double
val double_sqrt : t -> double -> double
val double_single : t -> double -> double
val double_of_text : t -> reference -> double
val word_of_reference : t -> reference -> integer
val reference_of_word : t -> integer -> reference
val double_remainder : t -> double -> double -> double

val text_shared : t -> reference -> unit
val text_dropped : t -> reference -> unit

val finished : t -> graph
