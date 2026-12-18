(* The x86 lowering's IR (the X2 design's section 3): per program part, a
   control-flow graph of blocks of three-address instructions over virtual
   registers, each block ended by one terminator. Built by one walk of the
   typed tree (Walk), read by instruction selection (Select).

   Register classes, so the boolean rule holds by construction (the
   design's F4, docs/X86.md's obligations): an [integer] is an i64 (an i32
   sign-extended), a [boolean] exactly 0 or 1; X3 adds a [reference] (an
   address) and a [double] (a number, in an SSE register). Each type is
   abstract:
   only the constructors below make a register, and a boolean is made only
   by a compare, a 0 or 1 constant, a combination of booleans (not, and,
   or, equality, a select of two booleans, a double's comparison or truth)
   or a move of a boolean (X2's calls add a parameter and a call's result). No constructor turns an
   integer into a boolean; [integer_of_boolean] widens the other way.

   Traps: [trap_branch] (and [checked_product] and [checked_quotient],
   which make their checks' branches the same way) is the one place a
   check's outcome is recorded Checked (the design's F5), with the check's
   branch to its stub made in the same call, so a check can't be recorded
   without its branch; each stub names its trap, so the stub count
   (Program_executable) holds every Checked trap to a branch. *)

type integer
type boolean

(* A string's address (X3's Reference class, the X3 design's section 2):
   made only by a text constant's address, a parameter, a call's result, a
   .bss word's load or a move of a reference. No arithmetic takes one. *)
type reference

(* A number (X3's float class, the X3 design's section 3): a double in an
   SSE register, made only by a constant, a move, an operation on doubles,
   an integer converted (cvtsi2sd: exact, kava's integers being inside
   2^53), a parameter, a call's result, a .bss word's load or an item's
   load. *)
type double

(* A register's number, unique across every class in one graph. *)
val integer_number : integer -> int
val boolean_number : boolean -> int
val reference_number : reference -> int
val double_number : double -> int

type label = int

(* An instruction's second operand: a register, or a 32-bit immediate
   (sign-extended to 64 bits). *)
type source = Register of integer | Immediate of int32

type arithmetic = Add | Subtract | Multiply

(* kava's bitwise operators: the 32-bit operation of each operand's low
   word, the result sign-extended (`>>>`'s zero-extended); a shift's count
   is its low 5 bits. *)
type bitwise = And | Or | Exclusive_or | Shift_left | Shift_right | Shift_right_unsigned

(* Signed, then unsigned (the runtime's graphs: Number_text). *)
type comparison = Equal | Unequal | Less | Less_or_equal | Greater | Greater_or_equal | Below | Below_or_equal | Above | Above_or_equal

(* The 64-bit bitwise operations of a runtime graph (Number_text), no
   check; a shift's count is its low 6 bits. *)
type word_bitwise = Word_and | Word_or | Word_shift_left | Word_shift_right | Word_shift_right_signed

(* A number's arithmetic, IEEE's (JavaScript's), no check. *)
type double_arithmetic = Double_add | Double_subtract | Double_multiply | Double_divide

(* An array's items as x86 lays them out (the X3 design's section 1): a
   word each (an i64, or a string's or an array's address), or a byte (a
   boolean, 0 or 1). *)
type item_layout = Word | Byte

val item_width : item_layout -> int

(* A check's condition, true when the trap fires. *)
type check =
  | Converted_outside of { value : integer; integer_type : Kava_integers.integer_type }  (* toI32's or toI64's value past its type's range; its stub prints the value *)
  | Converted_number_outside of { value : double; truncated : integer; integer_type : Kava_integers.integer_type }  (* toI32's or toI64's number: not the truncated integer's double (a fraction), or that integer past the type's range (NaN and the infinities too); its stub prints the number's text *)
  | Item_outside of { index : integer; array : reference; stored : bool }  (* the index unsigned at or past the array's length (a read's), or past it (a store's: at it appends) *)
  | Outside of integer * Kava_integers.integer_type  (* the value past its type's range *)
  | Product_outside of { product : integer; left : integer; right : source }  (* product = left * right (i64): the machine's overflow or the range *)
  | Zero of integer  (* a divisor of 0 *)

(* A trap's stub: its number in its graph, the message it prints, the
   trap whose check branches to it (the stub count's key), and the
   branches its check writes to it ([check_writes]). Each stub is one
   check written, made before its branch, so the stub count holds each to
   exactly its branches (the x23 review's F5, the x24 review's F3): a
   copy's or a second test's check that loses its branch, or a product's
   that loses one of its two, leaves its stub short. *)
type stub = { stub : int; message : string; value_after : string option; prints_number : bool; trap : Trap.t; writes : int }  (* value_after: a conversion's stub prints [message], the value, then this; prints_number: the value a number (its text by rt.number_text), else an integer *)

(* The branches a check writes to its stub, Select's to emit: a product's
   two (the machine's overflow, `jo`, and the range test), every other
   check's one. Recorded on the stub when it is made, apart from Select,
   so the stub count catches a branch Select loses. *)
val check_writes : check -> int

(* A register of either class, where a call, a parameter or a .bss word
   takes both: a kava function's parameters and result, a top-level
   binding's word. *)
type register_class = Integer_class | Boolean_class | Reference_class | Double_class

type register = Integer_register of integer | Boolean_register of boolean | Reference_register of reference | Double_register of double

val register_number : register -> int

type instruction = private
  | Integer_constant of integer * int64
  | Integer_move of integer * integer  (* destination, source *)
  | Arithmetic of arithmetic * integer * integer * source  (* d = a op b, 64 bits, no check *)
  | Negated of integer * integer
  | Bitwise of bitwise * integer * integer * source
  | Bit_not of integer * integer
  | Remainder of integer * integer * integer  (* d = a % b, truncated; b nonzero (its check before) *)
  | Quotient of { destination : integer; dividend : integer; divisor : integer; floored : bool }  (* d = a / b truncated (divTrunc), or floored (divFloor); b nonzero *)
  | Absolute of integer * integer  (* d = |a|, no check *)
  | Wrapped_product of integer * integer * source  (* d = the low words' i32 product, sign-extended (Math.imul) *)
  | Low_word of integer * integer  (* d = a's low word, sign-extended (wrapI32) *)
  | Integer_of_boolean of integer * boolean
  | Integer_select of { destination : integer; test : boolean; yes : integer; no : integer }
  | Compare of boolean * comparison * integer * source
  | Boolean_constant of boolean * bool
  | Boolean_move of boolean * boolean
  | Boolean_not of boolean * boolean
  | Boolean_and of boolean * boolean * boolean
  | Boolean_or of boolean * boolean * boolean
  | Boolean_equal of boolean * boolean * boolean  (* d = (a = b) *)
  | Boolean_select of { destination : boolean; test : boolean; yes : boolean; no : boolean }
  | Trap_if of check * stub
  | Print_integer of integer
  | Print_boolean of boolean
  | Print_text of string
  | Text_constant of reference * string  (* the address of the text's constant in the read-only image: its UTF-16 units and bytes, then its UTF-8 bytes *)
  | Reference_move of reference * reference  (* destination, source *)
  | Print_string of reference  (* the string's bytes into the output buffer *)
  | Concatenated of reference * reference * reference  (* d = a + b, a new string on the heap *)
  | Text_appended of reference * reference * reference  (* d = s + x, s a counted place's string, its unit handed in: written in place when s's block is the place's alone and has room (Runtime's rt.append), else a new string, s dropped *)
  | Integer_text of reference * integer  (* d = an integer's decimal text, a new string *)
  | Boolean_text of reference * boolean  (* d = "true" or "false", a constant *)
  | Text_length of integer * reference  (* d = the string's length in UTF-16 units *)
  | Texts_equal of boolean * reference * reference  (* d = whether the two strings hold the same text *)
  | Text_order of integer * reference * reference  (* d = -1, 0 or 1: a against b in UTF-16 code-unit order *)
  | Reference_select of { destination : reference; test : boolean; yes : reference; no : reference }
  | Array_new of { destination : reference; count : int; layout : item_layout }  (* a new array of [count] items, its length [count], each stored after (Item_store) *)
  | Array_length of integer * reference
  | Items_address of integer * reference  (* d = the array's items address, true until the array next grows (a push, a store at its length, a call) *)
  | Item_load of { destination : register; items : integer; index : integer; layout : item_layout }  (* the item at [index] of the items at [items], below the length (its check, or Loop_spans' span test, before) *)
  | Item_store of { items : integer; index : integer; value : register; layout : item_layout }  (* the item at [index] written, below the length *)
  | Array_push of { array : reference; value : register; layout : item_layout }  (* [value] appended, the items grown when full *)
  | Array_join of reference * reference * reference  (* d = a string[]'s items joined by the separator *)
  | Program_arguments of reference  (* d = process.argv, made once (Runtime's rt.arguments) *)
  | Number_of_text of integer * reference  (* d = Number(s) by the scoped grammar, an integer (a sign and up to 15 digits: exact); outside it kava's stop *)
  | Text_slice of reference * reference * integer * integer  (* d = s.slice(a, b), a new string (Runtime's rt.slice) *)
  | Parameter of register * int  (* a parameter's register and its index (0 the first): its definition at the function's entry *)
  | Call of { callee : string; arguments : register list; result : register option }  (* a kava function's call, by its label; result None for a void *)
  | Global_load of register * string  (* a top-level binding a function names, read from its .bss word (its label) *)
  | Global_store of string * register
  | Double_constant of double * int64  (* d = the double of these bits *)
  | Double_move of double * double  (* destination, source *)
  | Double_arithmetic of double_arithmetic * double * double * double  (* d = a op b *)
  | Double_negated of double * double  (* d = -a, its sign flipped (so -0 from 0) *)
  | Double_compare of boolean * comparison * double * double  (* d = a op b, JavaScript's: false for NaN on either side, but !== true *)
  | Double_truth of boolean * double  (* d = a's truth: false for 0, -0 and NaN *)
  | Double_of_integer of double * integer  (* d = the integer as a double, exact *)
  | Word_bitwise of word_bitwise * integer * integer * source  (* d = a op b, 64 bits *)
  | High_product of integer * integer * integer  (* d = the high 64 bits of a * b, unsigned *)
  | Table_word of { destination : integer; label : string; index : integer; word : int }  (* d = the 8 bytes at [label] + 16 index + 8 word: a table of pairs in the read-only image *)
  | Integer_of_double of integer * double  (* d = a truncated (cvttsd2si: 2^63's bits when outside) *)
  | Double_bits of integer * double  (* d = a's 64 bits *)
  | Double_of_bits of double * integer  (* d = the double of a's 64 bits *)
  | Double_sqrt of double * double  (* d = the square root of a, IEEE's (sqrtsd) *)
  | Double_remainder of double * double * double  (* d = a % b, JavaScript's (Runtime's rt.remainder) *)
  | Text_shared of reference  (* the heap string given one holder more (String_counts' Share); a constant never counted *)
  | Text_dropped of reference  (* the heap string given one holder fewer, its block freed with the last *)

type terminator =
  | Jump of label
  | Branch of boolean * label * label  (* when true, the first *)
  | Exit  (* the program's end: stdout flushed, exit 0 *)
  | Return of register option  (* a function's end, with its result (None for a void) *)

(* A block: its label, its loop depth (a spill's weight), its instructions
   in order and its terminator. *)
type block = { label : label; depth : int; instructions : instruction list; terminator : terminator }

(* A finished graph: its blocks in the order placed (the first is the
   entry), and its stubs. *)
type graph = { blocks : block list; stubs : stub list; registers : int; doubles : double list  (* the double class's registers: Allocate colours them from the SSE registers *) }

(* The builder. *)
type t

val create : unit -> t

(* A fresh integer register, written by the moves into it (a local). *)
val integer_variable : t -> integer

(* A fresh boolean register, written only by Boolean moves into it. *)
val boolean_variable : t -> boolean

val new_label : t -> label

(* Starts placing the block [label] at [depth]; the block before must be
   ended. *)
val place : t -> label -> depth:int -> unit

(* Ends the block being placed. *)
val terminate : t -> terminator -> unit

(* Whether a block is being placed (false after a terminator, until the
   next [place]). *)
val is_open : t -> bool

val constant : ?into:integer -> t -> int64 -> integer
val move : t -> integer -> integer -> unit
(* An operation's result goes to a fresh register, or [into] a variable
   (a compound assignment's or a step's own binding), so no move follows. *)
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

(* The product of [left] and [right] (i64), its trap Checked: the
   machine's overflow and the range, one check. *)
val checked_product : ?into:integer -> t -> Trap_census.census -> Trap.t -> message:string -> integer -> source -> integer

(* divTrunc's or divFloor's quotient (i64 or an i32 sign-extended), its
   trap recorded Checked once with each test it writes: [zero]'s message,
   the divisor's zero test before the division; [overflow]'s, an i32
   quotient's (-2^31 / -1) after it, the quotient outside i32. *)
val checked_quotient :
  ?into:integer -> t -> Trap_census.census -> Trap.t -> floored:bool -> zero:string option -> overflow:string option -> integer -> integer -> integer

(* The same, no test written (the trap Elided by the caller). *)
val quotient : ?into:integer -> t -> floored:bool -> integer -> integer -> integer

val absolute : t -> integer -> integer
val wrapped_product : t -> integer -> source -> integer
val low_word : t -> integer -> integer

(* [check]'s branch to [trap]'s stub printing [message], the trap recorded
   Checked: the one place a check is recorded (the header). *)
val trap_branch : t -> Trap_census.census -> Trap.t -> message:string -> check -> unit

(* toI32's or toI64's check of the number [value]: truncated, the check's
   two branches (its double is not the value's: a fraction; the integer
   past [integer_type]'s range: NaN and the infinities truncate to 2^63's
   bits, past both), its trap recorded Checked; its
   stub prints [before], the number's text, [after]. The truncated integer. *)
val converted_number : t -> Trap_census.census -> Trap.t -> before:string -> after:string -> double -> Kava_integers.integer_type -> integer

(* toI32's or toI64's check of [value] against [integer_type]'s range, its
   trap recorded Checked; its stub prints [before], the value, [after]
   (Trap_texts' Conversion_message). *)
val converted_branch : t -> Trap_census.census -> Trap.t -> before:string -> after:string -> integer -> Kava_integers.integer_type -> unit

val print_integer : t -> integer -> unit
val print_boolean : t -> boolean -> unit
val print_text : t -> string -> unit

(* A fresh reference register, written by the moves into it (a local). *)
val reference_variable : t -> reference

(* The address of [text]'s constant, in a fresh register. *)
val text_constant : t -> string -> reference

val reference_move : t -> reference -> reference -> unit
val print_string : t -> reference -> unit

(* The string operations (the X3 design's step 3): each a runtime routine
   (Runtime), which allocates a new string where it makes one. *)
val concatenated : t -> reference -> reference -> reference
val text_appended : t -> reference -> reference -> reference
val integer_text : t -> integer -> reference
val boolean_text : t -> boolean -> reference
val text_length : t -> reference -> integer
val texts_equal : t -> reference -> reference -> boolean
val text_order : t -> reference -> reference -> integer
val reference_select : t -> boolean -> yes:reference -> no:reference -> reference

(* Arrays (the X3 design's step 4): a record (its items' address, length
   and capacity) that never moves, its items a block that may. *)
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

(* Parameter [index]'s register, defined at the function's entry (Allocate's
   invariant: every register written before it is read). *)
val parameter : t -> register_class -> int -> register

(* A call of the kava function at [callee] with [arguments], its result's
   register of [result]'s class (None for a void). *)
val call : t -> string -> register list -> result:register_class option -> register option

(* A top-level binding's .bss word at [label], read into a fresh register;
   written. *)
val global_load : t -> register_class -> string -> register
val global_store : t -> string -> register -> unit

(* Numbers (the X3 design's step 7): IEEE's arithmetic and JavaScript's
   comparisons, each its SSE2 instructions (Select). *)
val double_variable : t -> double
val double_constant : t -> Float.t -> double
val double_move : t -> double -> double -> unit
val double_arithmetic : t -> double_arithmetic -> double -> double -> double
val double_negated : t -> double -> double
val double_compare : t -> comparison -> double -> double -> boolean
val double_truth : t -> double -> boolean
val double_of_integer : t -> integer -> double

(* A runtime graph's word operations (Number_text): raw machine words, no
   kava rule, no check. *)
val word_bitwise : ?into:integer -> t -> word_bitwise -> integer -> source -> integer
val high_product : t -> integer -> integer -> integer
val table_word : t -> label:string -> index:integer -> word:int -> integer
val integer_of_double : t -> double -> integer
val double_bits : t -> double -> integer
val double_of_bits : t -> integer -> double
val double_sqrt : t -> double -> double
val double_remainder : t -> double -> double -> double

(* String_counts' actions (X3 step 10): Runtime's rt.text_shared and
   rt.text_dropped, which preserve every register. *)
val text_shared : t -> reference -> unit
val text_dropped : t -> reference -> unit

(* The graph built: every block ended (a block still open is the
   builder's bug). *)
val finished : t -> graph
