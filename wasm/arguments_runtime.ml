(* The runtime's reading of a program's arguments and of a number from
   text: process.argv, made from WASI's args_sizes_get and args_get, and
   Number(s) of a string. Arguments.roc's two routines, ported line for
   line from roc-js-interpreter's wasm/roc/Arguments.roc and held byte for
   byte by runtime.txt. A module gets them only when its program uses them:
   both when it uses either, the one it can't call a stub; else none, so a
   module that uses neither is what it was before them.

   process.argv is an array of strings made once, at the first call of
   array, and kept in a global: items 0 and 1 are both WASI's argument 0
   (the module's path), the program's own from item 2, as in node. Number
   of a string has js-x86's scoped meaning: JavaScript's whitespace trimmed,
   empty text 0, an optional sign and 1 to 15 decimal digits their number;
   any other text stops the run through the trap routine. *)

open Runtime_instr
open Numeric_op

(* What of this module a program uses. *)
type uses = { arguments : bool; numbers : bool }

(* The routines' order, and their names, for the name section. *)
let array_routine = 0
let number_routine = 1
let names = [| "arguments_array"; "number_of_text" |]

(* The text number stops with, a constant of the module's. *)
let number_text = "wasm: `Number` of text other than a sign and up to 15 digits is not compiled yet"

let load_word = load Memory_access.I32_load ~align:2 ~offset:0
let load_byte = load Memory_access.I32_load8_u ~align:0 ~offset:0
let store_byte = store Memory_access.I32_store8 ~align:0 ~offset:0

(* The bytes args_sizes_get answers into: the count's word, then the bytes'
   word. *)
let sizes_bytes = 8
let bytes_word_offset = 4

(* array's body. Its locals: 0 the count of arguments, 1 their bytes, 2 the
   pointers' block, 3 the bytes' block, 4 the next argument's place, 5 an
   argument's address, 6 its length, 7 its UTF-16 units, 8 a string's
   block, 9 the array (an i64). *)
let array_instructions ~allocate ~new_array ~value_push ~sizes_import ~values_import ~global =
  let count = 0 and bytes = 1 and pointers = 2 and buffer = 3 and place = 4 and at = 5 in
  let length = 6 and units = 7 and made = 8 and array = 9 in
  (* A WASI call's errno, 0 unless the host failed: a trap then. *)
  let checked = [ num I32_eqz; num I32_eqz; if_; Wasm_instr.Unreachable; Wasm_instr.End ] in
  (* The string of the NUL-ended bytes at [at], its UTF-16 units counted as
     String_layout counts them, pushed onto the array. *)
  let pushed = instructions [
    [ i32_const 0; local_set length; i32_const 0; local_set units; block; loop; local_get at;
      local_get length; num I32_add; load_byte; local_tee made; num I32_eqz; Wasm_instr.Br_if 1;
      local_get units; local_get made; i32_const String_layout.continuation_low; num I32_lt_u;
      local_get made; i32_const String_layout.lead_two_bytes; num I32_ge_u; num I32_or; num I32_add;
      local_get made; i32_const String_layout.lead_four_bytes; num I32_ge_u; num I32_add;
      local_set units; local_get length; i32_const 1; num I32_add; local_set length;
      Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    Strings_runtime.block_size_instructions [ local_get length ];
    [ call allocate; local_tee made; local_get length; num I64_extend_i32_u; Strings_runtime.store_length;
      local_get made; local_get units; num I64_extend_i32_u; Strings_runtime.store_units;
      local_get made; Strings_runtime.text_start; num I32_add; local_get at; local_get length;
      Wasm_instr.Memory_copy; local_get array; local_get made; num I64_extend_i32_u;
      i64_const String_layout.tag_bits; num I64_or; call value_push; Wasm_instr.Drop ];
  ] in
  instructions [
    [ global_get global; num I64_eqz; num I32_eqz; if_; global_get global; Wasm_instr.Return;
      Wasm_instr.End;
      (* The two counts, in a block of their own. *)
      i32_const sizes_bytes; call allocate; local_tee pointers; local_get pointers;
      i32_const bytes_word_offset; num I32_add; call sizes_import ];
    checked;
    [ local_get pointers; load_word; local_set count; local_get pointers;
      load Memory_access.I32_load ~align:2 ~offset:bytes_word_offset; local_set bytes;
      (* The pointers, 4 bytes each, and the bytes with a 0 past them, so a
         module given no argument at all reads its path as "". *)
      local_get count; i32_const 2; num I32_shl; i32_const 8; num I32_add; call allocate;
      local_set pointers; local_get bytes; i32_const 1; num I32_add; call allocate; local_tee buffer;
      local_get bytes; num I32_add; i32_const 0; store_byte; local_get pointers; local_get buffer;
      call values_import ];
    checked;
    (* An empty array of strings (Arrays.roc's new_called_instructions). *)
    [ i32_const 0; i32_const Arrays_runtime.value_shift; i32_const Arrays_runtime.values_code;
      call new_array ];
    [ local_set array; local_get buffer; local_get bytes; num I32_add; local_set at; local_get count;
      if_; local_get pointers; load_word; local_set at; Wasm_instr.End ];
    (* The path, twice: its string, which made still holds, again. *)
    pushed;
    [ local_get array; local_get made; num I64_extend_i32_u; i64_const String_layout.tag_bits;
      num I64_or; call value_push; Wasm_instr.Drop;
      (* The program's own, from WASI's argument 1. *)
      i32_const 1; local_set place; block; loop; local_get place; local_get count; num I32_ge_u;
      Wasm_instr.Br_if 1; local_get pointers; local_get place; i32_const 2; num I32_shl; num I32_add;
      load_word; local_set at ];
    pushed;
    [ local_get place; i32_const 1; num I32_add; local_set place; Wasm_instr.Br 0; Wasm_instr.End;
      Wasm_instr.End; local_get array; global_set global; local_get array ];
  ]

(* 1 when the byte in local [at_byte] is JavaScript's whitespace in ASCII:
   a space, or a tab to a carriage return. *)
let whitespace_test_instructions at_byte =
  [ local_get at_byte; i32_const (Char.code ' '); num I32_eq; local_get at_byte;
    i32_const (Char.code '\t'); num I32_sub; i32_const 5; num I32_lt_u; num I32_or ]

(* The most digits number reads, which a double holds exactly. *)
let digits_most = 15

(* number's body. Its locals past the string (local 0): 1 the next byte's
   address, 2 the end's, 3 whether a minus led, 4 the digits read, 5 the
   value so far (an i64), 6 a byte. *)
let number_instructions ~trap ~text_at =
  let at = 1 and end_local = 2 and negative = 3 and digits = 4 and value = 5 and read = 6 in
  let message = text_at + String_layout.text_offset in
  let stop =
    [ i32_const message; i32_const (String.length number_text); f64_const 0.0; i32_const 0;
      i32_const 0; i32_const 0; call trap; Wasm_instr.Unreachable ]
  in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_tee at; local_get at; load_word; num I32_add;
      Strings_runtime.text_start; num I32_add; local_set end_local; local_get at;
      Strings_runtime.text_start; num I32_add; local_set at;
      (* The whitespace before. *)
      block; loop; local_get at; local_get end_local; num I32_ge_u; Wasm_instr.Br_if 1; local_get at;
      load_byte; local_set read ];
    whitespace_test_instructions read;
    [ num I32_eqz; Wasm_instr.Br_if 1; local_get at; i32_const 1; num I32_add; local_set at;
      Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End;
      (* The whitespace after. *)
      block; loop; local_get end_local; local_get at; num I32_le_u; Wasm_instr.Br_if 1;
      local_get end_local; i32_const 1; num I32_sub; load_byte; local_set read ];
    whitespace_test_instructions read;
    [ num I32_eqz; Wasm_instr.Br_if 1; local_get end_local; i32_const 1; num I32_sub;
      local_set end_local; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End;
      (* Empty text is 0. *)
      local_get at; local_get end_local; num I32_eq; if_; f64_const 0.0; Wasm_instr.Return;
      Wasm_instr.End;
      (* A sign. *)
      local_get at; load_byte; local_tee read; i32_const (Char.code '-'); num I32_eq;
      local_tee negative; local_get read; i32_const (Char.code '+'); num I32_eq; num I32_or; if_;
      local_get at; i32_const 1; num I32_add; local_set at; Wasm_instr.End; local_get at;
      local_get end_local; num I32_eq; if_ ];
    stop;
    [ Wasm_instr.End;
      (* The digits, at most digits_most. *)
      block; loop; local_get at; local_get end_local; num I32_ge_u; Wasm_instr.Br_if 1; local_get at;
      load_byte; i32_const (Char.code '0'); num I32_sub; local_tee read; i32_const 9; num I32_gt_u;
      local_get digits; i32_const digits_most; num I32_ge_u; num I32_or; if_ ];
    stop;
    [ Wasm_instr.End; local_get value; i64_const 10L; num I64_mul; local_get read;
      num I64_extend_i32_u; num I64_add; local_set value; local_get digits; i32_const 1;
      num I32_add; local_set digits; local_get at; i32_const 1; num I32_add; local_set at;
      Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End;
      (* A minus's -1 makes "-0" -0, as node has it. *)
      local_get value; num F64_convert_i64_s; f64_const (-1.0); f64_const 1.0; local_get negative;
      Wasm_instr.Select; num F64_mul ];
  ]

(* The routines a module gets after Printing's: both when its program uses
   either, the one it can't call a stub, else none. Given what it uses and
   where the module puts what they call: allocate, Arrays' new and
   value_push, the two imports, the global array keeps its array in, the
   trap routine, and number_text's constant's address when the program
   calls Number. *)
let routines ~uses ~allocate ~new_array ~value_push ~sizes_import ~values_import ~global ~trap
    ~number_text_at : Runtime_routine.t list =
  let array : Runtime_routine.t = {
    signature = { parameters = []; results = [ I64 ] };
    locals = List.init 10 (fun i -> if i < 9 then Value_type.I32 else Value_type.I64);
    body = array_instructions ~allocate ~new_array ~value_push ~sizes_import ~values_import ~global;
  } in
  let number_signature : Wasm_module.function_type = { parameters = [ I64 ]; results = [ F64 ] } in
  let number : Runtime_routine.t =
    if uses.numbers then
      { signature = number_signature; locals = [ I32; I32; I32; I32; I64; I32 ];
        body = number_instructions ~trap ~text_at:number_text_at }
    else { signature = number_signature; locals = []; body = [ Wasm_instr.Unreachable ] }
  in
  if (not uses.arguments) && not uses.numbers then []
  else [ (if uses.arguments then array else Runtime_routine.stub array); number ]
