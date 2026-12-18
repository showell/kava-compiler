(* The runtime's array methods city uses (city's F3): slice, a spread's
   copy, unshift's move and a boolean[]'s lastIndexOf. Ours, not a port: no
   Roc oracle holds their bytes; node over the strip holds what they answer
   (test_programs/wasm/plants/array-methods.kava). A group a module gets after
   String_methods' (Program_module), only where a code calls one; a module
   that calls one gets String_reads' and String_methods' groups too, so each
   routine's index is one fixed fact.

   Every routine takes the array's layout as Item_layout gives it (the shift
   of an index to its item's place, and the block's kind code), so one body
   serves every layout; items are copied as bytes, so a string[]'s or a
   record[]'s copy shares its items with the source, as JavaScript's does. *)

open Runtime_instr
open Numeric_op

(* The routines' order in their group, and their names. *)
let slice_routine = 0
let extended_routine = 1
let rotated_routine = 2
let byte_last_index_routine = 3

let names = [| "array_slice"; "array_extended"; "array_rotated"; "array_byte_last_index" |]

let count = Array.length names

let load_items = Arrays_runtime.load_items
let load_length = Arrays_runtime.load_length
let load_low_word = Arrays_runtime.load_low_word
let store_length = store Memory_access.I64_store ~align:3 ~offset:Memory_layout.record_length_offset

(* The record's address of the boxed array in local [array], into [record]. *)
let unboxed ~array ~record = [ local_get array; num I32_wrap_i64; local_set record ]

(* The low 32 bits of the record's length. *)
let record_length record = [ local_get record; load_low_word Memory_layout.record_length_offset ]

(* An f64 index made a place in 0 to [length] (an i32 local) as
   JavaScript's slice makes it: NaN 0, truncated, a negative counted from the
   end and held at 0, a past one held at the length; into [into]. *)
let slice_place ~index ~length ~into =
  [ local_get index; num F64_trunc; f64_const 0.0; local_get index; local_get index; num F64_eq;
    Wasm_instr.Select; local_set index;
    local_get length; num F64_convert_i32_u; local_get index; num F64_add; f64_const 0.0; num F64_max;
    local_get index; local_get length; num F64_convert_i32_u; num F64_min;
    local_get index; f64_const 0.0; num F64_lt; Wasm_instr.Select; num I32_trunc_f64_u; local_set into ]

(* slice(a, start, end, shift, code): a new array of a's items from start to
   end (each made a place as slice_place makes it; none when end is at or before
   start), its block of the kind code, the items copied. *)
let slice_instructions ~new_array =
  let array = 0 and start = 1 and end_local = 2 and shift = 3 and code = 4 in
  let record = 5 and length = 6 and from = 7 and to_ = 8 and made = 9 in
  instructions [
    unboxed ~array ~record;
    record_length record;
    [ local_set length ];
    slice_place ~index:start ~length ~into:from;
    slice_place ~index:end_local ~length ~into:to_;
    [ local_get to_; local_get from; local_get to_; local_get from; num I32_gt_u; Wasm_instr.Select; local_set to_ ];
    [ local_get to_; local_get from; num I32_sub; local_get shift; local_get code; call new_array; local_tee made ];
    [ num I32_wrap_i64; load_items; local_get record; load_items; local_get from; local_get shift; num I32_shl;
      num I32_add; local_get to_; local_get from; num I32_sub; local_get shift; num I32_shl; Wasm_instr.Memory_copy ];
    [ local_get made ];
  ]

(* extended(a, b, shift): b's items appended to a's (a spread's copy): a's
   room reserved for them (Arrays' reserve), the items copied, a's length
   raised. a is never b (a is the literal's new array). *)
let extended_instructions ~reserve =
  let array = 0 and other = 1 and shift = 2 and record = 3 and other_record = 4 and length = 5 and added = 6 in
  instructions [
    unboxed ~array ~record;
    unboxed ~array:other ~record:other_record;
    record_length other_record;
    [ local_set added ];
    [ local_get array; local_get added; num I64_extend_i32_u; local_get shift; call reserve ];
    record_length record;
    [ local_set length ];
    [ local_get record; load_items; local_get length; local_get shift; num I32_shl; num I32_add;
      local_get other_record; load_items; local_get added; local_get shift; num I32_shl; Wasm_instr.Memory_copy ];
    [ local_get record; local_get length; local_get added; num I32_add; num I64_extend_i32_u; store_length ];
  ]

(* rotated(a, shift): a's last item moved to its front and every other up
   one: unshift's second half, after a push of the new item. *)
let rotated_instructions =
  let array = 0 and shift = 1 and record = 2 and length = 3 and items = 4 and last = 5 in
  let size = 6 and word = 7 in
  instructions [
    unboxed ~array ~record;
    record_length record;
    [ local_tee length; i32_const 2; num I32_lt_u; if_; Wasm_instr.Return; Wasm_instr.End ];
    [ local_get record; load_items; local_set items; i32_const 1; local_get shift; num I32_shl; local_set size;
      local_get items; local_get length; i32_const 1; num I32_sub; local_get shift; num I32_shl; num I32_add;
      local_set last ];
    (* The last item kept: 8 bytes, or 1 for a byte's layout. *)
    [ local_get shift; if_; local_get last; load Memory_access.I64_load ~align:3 ~offset:0; local_set word;
      Wasm_instr.Else; local_get last; load Memory_access.I32_load8_u ~align:0 ~offset:0; num I64_extend_i32_u;
      local_set word; Wasm_instr.End ];
    [ local_get items; local_get size; num I32_add; local_get items; local_get last; local_get items; num I32_sub;
      Wasm_instr.Memory_copy ];
    [ local_get shift; if_; local_get items; local_get word; store Memory_access.I64_store ~align:3 ~offset:0;
      Wasm_instr.Else; local_get items; local_get word; num I32_wrap_i64; store Memory_access.I32_store8 ~align:0 ~offset:0;
      Wasm_instr.End ];
  ]

(* byte_last_index(a, x): the last place of a boolean[]'s items whose byte
   is x (0 or 1, JavaScript's === of booleans), else -1. *)
let byte_last_index_instructions =
  let array = 0 and sought = 1 and record = 2 and place = 3 and items = 4 in
  instructions [
    unboxed ~array ~record;
    [ local_get record; load_items; local_set items ];
    record_length record;
    [ local_set place; block; loop; local_get place; num I32_eqz; Wasm_instr.Br_if 1;
      local_get place; i32_const 1; num I32_sub; local_tee place; local_get items; num I32_add;
      load Memory_access.I32_load8_u ~align:0 ~offset:0; local_get sought; num I32_eq; if_;
      local_get place; num I64_extend_i32_u; Wasm_instr.Return; Wasm_instr.End; Wasm_instr.Br 0;
      Wasm_instr.End; Wasm_instr.End; i64_const (-1L) ];
  ]

(* The group, in its order, given Arrays' new and reserve's function indexes. *)
let routines ~new_array ~reserve : Runtime_routine.t array =
  let i32s n = List.init n (fun _ -> Value_type.I32) in
  let routine parameters results locals body : Runtime_routine.t = { signature = { parameters; results }; locals; body } in
  [|
    routine [ I64; F64; F64; I32; I32 ] [ I64 ] (List.init 5 (fun i -> if i < 4 then Value_type.I32 else Value_type.I64)) (slice_instructions ~new_array);
    routine [ I64; I64; I32 ] [] (i32s 4) (extended_instructions ~reserve);
    routine [ I64; I32 ] [] (List.init 6 (fun i -> if i < 5 then Value_type.I32 else Value_type.I64)) rotated_instructions;
    routine [ I64; I32 ] [ I64 ] (i32s 3) byte_last_index_instructions;
  |]
