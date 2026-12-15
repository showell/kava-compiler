(* The runtime's string reads, Strings.roc's three, a group a module gets
   last (after Arguments' routines) and only when its codes call one:
   charCodeAt, indexOf and a `for ... of` step's character, each reading a
   string's UTF-8 bytes by JavaScript's UTF-16 units. Ported line for line
   from roc-js-interpreter's wasm/roc/Strings.roc and held byte for byte by
   runtime.txt's `reads` lines. *)

open Runtime_instr
open Numeric_op

(* The routines' order in their group, and their names. *)
let char_code_at_routine = 0
let index_of_routine = 1
let character_routine = 2

let names = [| "string_char_code_at"; "string_index_of"; "string_character" |]

(* The byte [ahead] bytes past byte [place] of the text at [text], an i32. *)
let byte_instructions ~text ~place ~ahead =
  [ local_get text; local_get place; num I32_add;
    load Memory_access.I32_load8_u ~align:0 ~offset:(String_layout.text_offset + ahead) ]

(* The step past the character whose lead byte is in [lead]: [seen] its
   UTF-16 units on (1, 2 from a lead 0xF0), and [place] its bytes (1, 2
   from 0xC0, 3 from 0xE0, 4 from 0xF0). *)
let past_character_instructions ~lead ~seen ~place =
  [ local_get seen; i32_const 1; num I32_add; local_get lead; i32_const 0xF0; num I32_ge_u;
    num I32_add; local_set seen;
    local_get place; i32_const 1; num I32_add; local_get lead; i32_const 0xC0; num I32_ge_u;
    num I32_add; local_get lead; i32_const 0xE0; num I32_ge_u; num I32_add; local_get lead;
    i32_const 0xF0; num I32_ge_u; num I32_add; local_set place ]

(* The NaN charCodeAt answers out of range: the Roc's 0.0 / 0.0 as its
   constant holds it, the quiet NaN with the sign bit clear. *)
let quiet_nan = Int64.float_of_bits 0x7FF8000000000000L

(* charCodeAt(s, index): the index NaN 0, else truncated; outside 0 to s's
   units, NaN. An ASCII string is its byte there; any other is walked a
   character at a time to the one holding the unit, then decoded from
   UTF-8; a character past U+FFFF answers its high surrogate at its first
   unit and its low at its second. *)
let unit_code_instructions =
  let index = 1 and text = 2 and unit = 3 and place = 4 and seen = 5 and lead = 6 and next = 7 in
  let low6 ahead = instructions [ byte_instructions ~text ~place ~ahead; [ i32_const 0x3F; num I32_and ] ] in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_set text; local_get index; num F64_trunc; f64_const 0.0;
      local_get index; local_get index; num F64_eq; Wasm_instr.Select; local_tee index;
      f64_const 0.0; num F64_lt; local_get index; local_get text; Strings_runtime.load_units;
      num F64_convert_i64_u; num F64_ge; num I32_or; if_; f64_const quiet_nan; Wasm_instr.Return;
      Wasm_instr.End; local_get index; num I32_trunc_f64_u; local_set unit;
      (* ASCII: a byte a unit. *)
      local_get text; Strings_runtime.load_length; local_get text; Strings_runtime.load_units;
      num I64_eq; if_; local_get text; local_get unit; num I32_add; Strings_runtime.load_text_byte;
      num F64_convert_i32_u; Wasm_instr.Return; Wasm_instr.End;
      (* The walk to the character holding the unit. *)
      block; loop ];
    byte_instructions ~text ~place ~ahead:0;
    [ local_set lead; local_get seen; i32_const 1; num I32_add; local_get lead; i32_const 0xF0;
      num I32_ge_u; num I32_add; local_tee next; local_get unit; num I32_gt_u; Wasm_instr.Br_if 1 ];
    past_character_instructions ~lead ~seen ~place;
    [ Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End; local_get lead; i32_const 0x80;
      num I32_lt_u; if_; local_get lead; num F64_convert_i32_u; Wasm_instr.Return; Wasm_instr.End;
      local_get lead; i32_const 0xE0; num I32_lt_u; if_; local_get lead; i32_const 0x1F;
      num I32_and; i32_const 6; num I32_shl ];
    low6 1;
    [ num I32_or; num F64_convert_i32_u; Wasm_instr.Return; Wasm_instr.End; local_get lead;
      i32_const 0xF0; num I32_lt_u; if_; local_get lead; i32_const 0x0F; num I32_and;
      i32_const 12; num I32_shl ];
    low6 1;
    [ i32_const 6; num I32_shl; num I32_or ];
    low6 2;
    [ num I32_or; num F64_convert_i32_u; Wasm_instr.Return; Wasm_instr.End;
      (* Past U+FFFF: the code point less 0x10000, in next. *)
      local_get lead; i32_const 0x07; num I32_and; i32_const 18; num I32_shl ];
    low6 1;
    [ i32_const 12; num I32_shl; num I32_or ];
    low6 2;
    [ i32_const 6; num I32_shl; num I32_or ];
    low6 3;
    [ num I32_or; i32_const 0x10000; num I32_sub; local_set next; local_get unit; local_get seen;
      num I32_eq; if_; local_get next; i32_const 10; num I32_shr_u; i32_const 0xD800;
      num I32_add; num F64_convert_i32_u; Wasm_instr.Return; Wasm_instr.End; local_get next;
      i32_const 0x3FF; num I32_and; i32_const 0xDC00; num I32_add; num F64_convert_i32_u ];
  ]

(* indexOf(s, sought, from): from NaN 0, else truncated and held to 0 to
   s's units; an empty sought is from; else s is walked a character at a
   time, and at each character at or past from sought's bytes are compared
   with s's there: the first whole match answers its count of units, and a
   walk past the last place sought fits answers -1. *)
let search_instructions =
  let from = 2 and text = 3 and sought = 4 and count = 5 and size = 6 and place = 7 in
  let seen = 8 and lead = 9 and offset = 10 and start = 11 in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_tee text; Strings_runtime.load_word; local_set size;
      local_get 1; num I32_wrap_i64; local_tee sought; Strings_runtime.load_word; local_set count;
      local_get from; num F64_trunc; f64_const 0.0; local_get from; local_get from; num F64_eq;
      Wasm_instr.Select; f64_const 0.0; num F64_max; local_get text; Strings_runtime.load_units;
      num F64_convert_i64_u; num F64_min; num I32_trunc_f64_u; local_set start;
      local_get count; num I32_eqz; if_; local_get start; num I64_extend_i32_u;
      Wasm_instr.Return; Wasm_instr.End;
      block; loop; local_get place; local_get count; num I32_add; local_get size; num I32_gt_u;
      Wasm_instr.Br_if 1 ];
    byte_instructions ~text ~place ~ahead:0;
    [ local_set lead; local_get seen; local_get start; num I32_ge_u; if_; i32_const 0;
      local_set offset; block; loop; local_get offset; local_get count; num I32_ge_u; if_;
      local_get seen; num I64_extend_i32_u; Wasm_instr.Return; Wasm_instr.End;
      local_get text; local_get place; num I32_add; local_get offset; num I32_add;
      Strings_runtime.load_text_byte; local_get sought; local_get offset; num I32_add;
      Strings_runtime.load_text_byte; num I32_ne; Wasm_instr.Br_if 1;
      local_get offset; i32_const 1; num I32_add; local_set offset; Wasm_instr.Br 0;
      Wasm_instr.End; Wasm_instr.End; Wasm_instr.End ];
    past_character_instructions ~lead ~seen ~place;
    [ Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End; i64_const (-1L) ];
  ]

(* character(s, place): the character whose lead byte is at byte place of
   s, 1 to 4 bytes and 1 or 2 units, copied to a new string, boxed. *)
let character_instructions allocate =
  let place = 1 and text = 2 and lead = 3 and count = 4 and made = 5 in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_set text ];
    byte_instructions ~text ~place ~ahead:0;
    [ local_tee lead; i32_const 0xC0; num I32_ge_u; i32_const 1; num I32_add; local_get lead;
      i32_const 0xE0; num I32_ge_u; num I32_add; local_get lead; i32_const 0xF0; num I32_ge_u;
      num I32_add; local_set count ];
    Strings_runtime.block_size_instructions [ local_get count ];
    [ call allocate; local_tee made; local_get count; num I64_extend_i32_u;
      Strings_runtime.store_length; local_get made; local_get lead; i32_const 0xF0; num I32_ge_u;
      i32_const 1; num I32_add; num I64_extend_i32_u; Strings_runtime.store_units;
      local_get made; Strings_runtime.text_start; num I32_add; local_get text;
      Strings_runtime.text_start; num I32_add; local_get place; num I32_add; local_get count;
      Wasm_instr.Memory_copy ];
    Strings_runtime.boxed_instructions made;
  ]

(* The reads, in their group's order, given allocate's function index. *)
let routines ~allocate : Runtime_routine.t array =
  let i32s n = List.init n (fun _ -> Value_type.I32) in
  [|
    { signature = { parameters = [ I64; F64 ]; results = [ F64 ] }; locals = i32s 6;
      body = unit_code_instructions };
    { signature = { parameters = [ I64; I64; F64 ]; results = [ I64 ] }; locals = i32s 9;
      body = search_instructions };
    { signature = { parameters = [ I64; I32 ]; results = [ I64 ] }; locals = i32s 4;
      body = character_instructions allocate };
  |]
