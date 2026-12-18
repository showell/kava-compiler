(* How an array's items are laid out, from its items' shape (the W6 plan's
   2): the one home of that rule. kava proves every array's items' type
   everywhere the lowering meets it, so the layout is a function of the type
   alone, and every place that reads an array reads it by the same rule.

   | Items      | Layout          | Block (code)     | Routines          | wasm item |
   | number     | Doubles         | NumbersArray 14  | item/store/push   | f64 |
   | i32        | Integer_doubles | NumbersArray 14  | item/store/push   | f64, an i64 at each read and store |
   | i64        | Words           | I64Words 18      | word_*            | i64 |
   | boolean    | Bytes           | BooleanBytes 16  | byte_*            | an i32 byte |
   | string, array, object | Values | Array 2       | value_*           | its boxed i64 |

   An i32[] keeps the Roc's layout, its items doubles (the orchestrator's
   call on the plan's Q6); its integers are inside ±(2^31), each exact as a
   double, so the conversions are exact.

   Why there is no laid_out.ml: the Roc's x86/roc/LaidOut.roc decides on
   bytecode, where an array's type is lost past its maker, so it follows
   each laid-out array through the program and, at one use it can't prove
   handles the layout (a store into an object, `===`, a top-level cell),
   boxes every array of that layout in the whole program. This lowering
   reads the typed tree, where kava proves every array's type at every
   place it meets one, and every place reads the layout from that type by
   this one rule, so no place can meet another layout and there is
   nothing to miss. The cost is parity: where the Roc's rule missed, the
   Roc boxed an i64[] that is words here, so counts of word arrays (and
   COUNTED's instructions) may differ from the Roc's. What a program
   prints can't: every kava i64 is inside ±(2^53 - 1), exact either way. *)

type t = Doubles | Integer_doubles | Words | Bytes | Values

let of_item (shape : Kava_types.shape) : t option =
  match shape with
  | Number -> Some Doubles
  | Whole I32 -> Some Integer_doubles
  | Whole I64 -> Some Words
  | Boolean -> Some Bytes
  | Text | Array_of _ | Record _ -> Some Values
  | Big | Instance _ | Map_of _ | Set_of _ | Union _ -> None

(* Whether wasm lays out an array of these items for Loop_spans' fast copy
   (its ~lays_out): every item kind but a Map or a Set, which no array of
   wasm's holds yet; a union's items are Inline_layout's. wasm's own answer,
   as it was in Loop_spans before the item layouts became a backend's
   parameter (the X0/X1 review's owed item 6). *)
let is_laid_out (item : Kava_types.shape) : bool =
  match Value_kind.of_shape item with Some (Map _ | Set _) | None -> false | Some _ -> true

(* The kind code in its block's header (Arrays_runtime's codes). *)
let code = function
  | Doubles | Integer_doubles -> Arrays_runtime.numbers_code
  | Words -> Arrays_runtime.words_code
  | Bytes -> Arrays_runtime.booleans_code
  | Values -> Arrays_runtime.values_code

(* How far an index is shifted to its item's place. *)
let shift = function
  | Doubles | Integer_doubles | Words | Values -> Arrays_runtime.value_shift
  | Bytes -> Arrays_runtime.byte_shift

(* The layout's push routine, by its offset from Runtime.arrays_offset: an
   append (Item_stores writes a store inside the array itself). *)
let push_routine = function
  | Doubles | Integer_doubles -> Runtime.push_routine
  | Words -> Runtime.word_push_routine
  | Bytes -> Runtime.byte_push_routine
  | Values -> Runtime.value_push_routine

(* An item's load and store in memory, [offset] bytes past the address on
   the stack. *)
let load layout ~offset =
  match layout with
  | Doubles | Integer_doubles -> Memory_access.load Memory_access.F64_load ~align:3 ~offset
  | Words | Values -> Memory_access.load Memory_access.I64_load ~align:3 ~offset
  | Bytes -> Memory_access.load Memory_access.I32_load8_u ~align:0 ~offset

let store layout ~offset =
  match layout with
  | Doubles | Integer_doubles -> Memory_access.store Memory_access.F64_store ~align:3 ~offset
  | Words | Values -> Memory_access.store Memory_access.I64_store ~align:3 ~offset
  | Bytes -> Memory_access.store Memory_access.I32_store8 ~align:0 ~offset
