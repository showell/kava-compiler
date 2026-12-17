(* The runtime's arrays: Arrays.roc's fifteen routines, ported line for line
   from roc-js-interpreter's wasm/roc/Arrays.roc and held byte for byte by
   runtime.txt, but for one departure: new's block is a power of two, as
   every items block is. An array is js-x86's: a block whose 8-byte header holds its
   kind code and the bytes asked, then the record (Memory_layout's record_*
   offsets: length, capacity, items' address), then room for its first
   items. A value that is one is NaN-boxed with the tag 0xFFFB and the
   record's address.

   Every header says what its block holds, from its birth: an array of
   numbers is a NumbersArray (14), each item a double; of strings, arrays
   or objects an Array (2), each item a boxed value; of booleans a
   BooleanBytes (16), a byte an item; an i64[] of words an I64Words (18).
   Items that outgrow the record move to a block of their own, Items (3)
   for 8-byte values and doubles, RawItems (17) for bytes and words, each
   block the least power of two that fits, so a freed block serves the
   next growth of its size. The old items' block is freed when the module
   frees (Frees) and it is a block of its own. An index outside the array
   traps. *)

open Runtime_instr
open Numeric_op

(* Whether a module's growths free the block they leave, through Strings'
   free (its function index), or keep it. *)
type frees = Freeing of int | Kept

(* The kind codes of Heap.roc's blocks, in a header's top 16 bits. *)
let values_code = 2
let items_code = 3
let numbers_code = 14
let booleans_code = 16
let raw_items_code = 17
let words_code = 18

let array_tag = 0xFFFB

(* A code in a word's top 16 bits: a block kind's in a header, or a tag in
   a boxed value. *)
let header_bits code = Int64.shift_left (Int64.of_int code) Memory_layout.kind_code_shift

let tag_bits = header_bits array_tag

(* How far a value item's index is shifted to its place: 8 bytes an item;
   a boolean's, one byte. *)
let value_shift = 3
let byte_shift = 0

let header = Memory_layout.heap_header_bytes
let inline_room = Memory_layout.inline_room

(* A record's words, whole; its length's and capacity's low 32 bits; its
   items' address's low 32 bits; an item at its address. *)
let load_record_word offset = load Memory_access.I64_load ~align:3 ~offset
let store_record_word offset = store Memory_access.I64_store ~align:3 ~offset
let load_low_word offset = load Memory_access.I32_load ~align:2 ~offset
let load_items = load_low_word Memory_layout.record_items_offset
let load_length = load_record_word Memory_layout.record_length_offset
let numbers_stored = store Memory_access.F64_store ~align:3 ~offset:0
let values_stored = store Memory_access.I64_store ~align:3 ~offset:0
let bytes_stored = store Memory_access.I32_store8 ~align:0 ~offset:0

(* The code that frees a container's old block, whose address is the
   [place] word of the record in local [record], when it isn't the room
   [inline] bytes past the record, the block's bytes being its header's and
   the bytes its header says were asked (a power of two in all, as
   class_payload_instructions asks it; a capacity times an item's bytes
   falls short of it when the item is no divisor of the block, as an inline
   value record's stride may be). Local [old] is the routine's scratch. *)
let old_freed_instructions ~free ~record ~old ~place ~inline =
  match free with
  | Kept -> []
  | Freeing routine ->
      instructions [
        [ local_get record; load_low_word place; local_tee old; local_get record; i32_const inline;
          num I32_add; num I32_ne; if_ ];
        [ local_get old; i32_const header; num I32_sub; local_get old; i32_const header; num I32_sub;
          load_low_word 0; i32_const header; num I32_add; call routine; Wasm_instr.End ];
      ]

(* The bytes past the header of the block a growth asks for, given the
   bytes it needs (its header's among them) in local [asked]: the least
   power of two at least that, less the header. Every items block is a
   power of two, so its free files it under its own class. Past 2^31 no
   power of two fits an i32 (the shift would wrap to 1), so the answer is
   too_big_payload, whose ask allocate's bump stops on with kava's
   out-of-memory message (class 32's list is never filled, and the ask
   wraps the heap's next address). *)
let too_big_payload = -8 - header

let class_payload_instructions asked =
  [ i32_const too_big_payload;
    i32_const 1; i32_const Strings_runtime.word_bits; local_get asked; i32_const 1; num I32_sub;
    num I32_clz; num I32_sub; num I32_shl; i32_const header; num I32_sub;
    local_get asked; i32_const 1; num I32_sub; i32_const 0; num I32_lt_s; Wasm_instr.Select ]

(* The address of item [index] (an f64 known whole and below 2^32) of the
   record in [record]. *)
let item_address_instructions ~record ~index ~shift =
  [ local_get record; load_items; local_get index; num I32_trunc_f64_u; i32_const shift;
    num I32_shl; num I32_add ]

(* 1 when the f64 in [index] is a whole number, not below 0 and below the
   length of the record in [record]. NaN fails every compare; -0 passes,
   as node reads a[-0] as a[0]. *)
let inside_instructions ~record ~index =
  [ local_get index; f64_const 0.0; num F64_ge; local_get index; local_get record; load_length;
    num F64_convert_i64_u; num F64_lt; num I32_and; local_get index; num F64_trunc;
    local_get index; num F64_eq; num I32_and ]

(* new(count, shift, code): the record's room the count's items' bytes, at
   least least_room, rounded up to 8; its block the least power of two
   holding the header, the record and that room (class_payload_instructions,
   so its free files it under the class allocate takes it from), the room
   all of the block past the record; its header's kind code; its capacity
   the room's items. *)
let new_instructions allocate =
  let count = 0 and shift = 1 and code = 2 and room = 3 and asked = 4 and block_local = 5 in
  let record = 6 in
  instructions [
    [ local_get count; local_get shift; num I32_shl; local_tee room; i32_const Memory_layout.least_room;
      local_get room; i32_const Memory_layout.least_room; num I32_gt_u; Wasm_instr.Select;
      i32_const 7; num I32_add; i32_const (-8); num I32_and; i32_const (inline_room + header); num I32_add;
      local_set asked ];
    class_payload_instructions asked;
    [ local_tee asked; i32_const inline_room; num I32_sub; local_set room; local_get asked;
      i32_const header; num I32_add; call allocate; local_tee block_local ];
    [ local_get code; num I64_extend_i32_u; i64_const (Int64.of_int Memory_layout.kind_code_shift);
      num I64_shl; local_get asked; num I64_extend_i32_u; num I64_or; store_record_word 0 ];
    [ local_get block_local; i32_const header; num I32_add; local_tee record; local_get count;
      num I64_extend_i32_u; store_record_word Memory_layout.record_length_offset ];
    [ local_get record; local_get room; local_get shift; num I32_shr_u; num I64_extend_i32_u;
      store_record_word Memory_layout.record_capacity_offset ];
    [ local_get record; local_get record; i32_const inline_room; num I32_add; num I64_extend_i32_u;
      store_record_word Memory_layout.record_items_offset ];
    [ local_get record; num I64_extend_i32_u; i64_const tag_bits; num I64_or ];
  ]

(* item(array, index): the trap unless the index is inside, then the item
   at the index shifted by [shift], loaded by [load_item]. *)
let reading_instructions ~shift ~load_item =
  let array = 0 and index = 1 and record = 2 in
  instructions [
    [ local_get array; num I32_wrap_i64; local_set record ];
    inside_instructions ~record ~index;
    [ num I32_eqz; if_; Wasm_instr.Unreachable; Wasm_instr.End ];
    item_address_instructions ~record ~index ~shift;
    [ load_item ];
  ]

(* store(array, index, x): inside, x stored by [store_item]; at the length,
   [push]; anywhere else, the trap. *)
let storing_instructions ~store_item ~push ~shift =
  let array = 0 and index = 1 and x = 2 and record = 3 in
  instructions [
    [ local_get array; num I32_wrap_i64; local_set record ];
    inside_instructions ~record ~index;
    [ if_ ];
    item_address_instructions ~record ~index ~shift;
    [ local_get x; store_item; local_get x; Wasm_instr.Return; Wasm_instr.End ];
    [ local_get index; local_get record; load_length; num F64_convert_i64_u; num F64_ne; if_;
      Wasm_instr.Unreachable; Wasm_instr.End ];
    [ local_get array; local_get x; call push; Wasm_instr.Drop; local_get x ];
  ]

(* push(array, x): a full record's items copied to a block of kind [grown]
   of the least power of two that holds twice the room and its header, its
   address and whole room stored; then x stored past the last item by
   [store_item] and the length moved on. *)
let appending_instructions ~store_item ~allocate ~free ~shift ~grown =
  let array = 0 and x = 1 and record = 2 and length = 3 and room = 4 and asked = 5 in
  let items = 6 and old = 7 in
  instructions [
    [ local_get array; num I32_wrap_i64; local_set record ];
    [ local_get record; load_low_word Memory_layout.record_length_offset; local_set length;
      local_get record; load_low_word Memory_layout.record_capacity_offset; local_set room ];
    [ local_get length; local_get room; num I32_ge_u; if_; local_get room; i32_const (shift + 1);
      num I32_shl; i32_const header; num I32_add; local_set asked ];
    class_payload_instructions asked;
    [ local_tee asked; i32_const header; num I32_add; call allocate; local_tee items ];
    [ i64_const (header_bits grown); local_get asked; num I64_extend_i32_u; num I64_or;
      store_record_word 0 ];
    [ local_get items; i32_const header; num I32_add; local_tee items; local_get record; load_items;
      local_get length; i32_const shift; num I32_shl; Wasm_instr.Memory_copy ];
    old_freed_instructions ~free ~record ~old ~place:Memory_layout.record_items_offset ~inline:inline_room;
    [ local_get record; local_get items; num I64_extend_i32_u;
      store_record_word Memory_layout.record_items_offset; local_get record; local_get asked;
      i32_const shift; num I32_shr_u; num I64_extend_i32_u;
      store_record_word Memory_layout.record_capacity_offset; Wasm_instr.End ];
    [ local_get record; load_items; local_get length; i32_const shift; num I32_shl; num I32_add;
      local_get x; store_item ];
    [ local_get record; local_get length; i32_const 1; num I32_add; local_tee length;
      num I64_extend_i32_u; store_record_word Memory_layout.record_length_offset; local_get length;
      num F64_convert_i32_u ];
  ]

(* reserve(array, count, shift): when the length and count pass the room,
   the items moved to a RawItems block when the record is raw (its header's
   code at least BooleanBytes'), else to an Items block, of the least power
   of two that holds that room and its header, copied in, its address and
   whole room stored. *)
let reserving_instructions ~allocate ~free =
  let array = 0 and count = 1 and shift = 2 and record = 3 and length = 4 and wanted = 5 in
  let asked = 6 and items = 7 and old = 8 in
  instructions [
    [ local_get array; num I32_wrap_i64; local_set record ];
    [ local_get record; load_low_word Memory_layout.record_length_offset; local_tee length;
      local_get count; num I32_wrap_i64; num I32_add; local_tee wanted; local_get record;
      load_low_word Memory_layout.record_capacity_offset; num I32_gt_u; if_ ];
    [ local_get wanted; local_get shift; num I32_shl; i32_const header; num I32_add; local_set asked ];
    class_payload_instructions asked;
    [ local_tee asked; i32_const header; num I32_add; call allocate; local_tee items;
      i64_const (header_bits raw_items_code); i64_const (header_bits items_code);
      (* A raw record's (BooleanBytes 16, I64Words 18) items are raw. *)
      local_get record; i32_const header; num I32_sub; load_record_word 0;
      i64_const (Int64.of_int Memory_layout.kind_code_shift); num I64_shr_u;
      i64_const (Int64.of_int booleans_code); num I64_ge_u; Wasm_instr.Select; local_get asked;
      num I64_extend_i32_u; num I64_or; store_record_word 0 ];
    [ local_get items; i32_const header; num I32_add; local_tee items; local_get record; load_items;
      local_get length; local_get shift; num I32_shl; Wasm_instr.Memory_copy ];
    old_freed_instructions ~free ~record ~old ~place:Memory_layout.record_items_offset ~inline:inline_room;
    [ local_get record; local_get items; num I64_extend_i32_u;
      store_record_word Memory_layout.record_items_offset; local_get record; local_get asked;
      local_get shift; num I32_shr_u; num I64_extend_i32_u;
      store_record_word Memory_layout.record_capacity_offset; Wasm_instr.End ];
  ]

(* join(array, separator), of an array of strings: a first walk adds the
   items' counts of bytes and units and the separator's between each two;
   one block of that many bytes takes both counts; a second walk copies
   each item's text in, the separator's before each but the first. An empty
   array joins to the empty string. *)
let joining_instructions allocate =
  let array = 0 and separator = 1 and items = 2 and length = 3 and gap = 4 and bytes = 5 in
  let units = 6 and at = 7 and item = 8 and made = 9 and cursor = 10 and written = 11 in
  let count_word = load_low_word String_layout.bytes_offset in
  let units_word = load_record_word String_layout.units_offset in
  let text local = [ local_get local; i32_const String_layout.text_offset; num I32_add ] in
  (* The item at [at]'s address, unboxed, in [item]. *)
  let item_read =
    [ local_get items; local_get at; i32_const value_shift; num I32_shl; num I32_add;
      load_record_word 0; num I32_wrap_i64; local_set item ]
  in
  (* A loop over [at] from 0 to the length, [body] at each. *)
  let walk body =
    instructions [
      [ i32_const 0; local_set at; block; loop; local_get at; local_get length; num I32_ge_u;
        Wasm_instr.Br_if 1 ];
      item_read;
      body;
      [ local_get at; i32_const 1; num I32_add; local_set at; Wasm_instr.Br 0; Wasm_instr.End;
        Wasm_instr.End ];
    ]
  in
  (* The text of the string at [from]'s address copied to the cursor, and
     the cursor past it, its count of bytes in [written]. *)
  let copied from =
    [ local_get from; count_word; local_set written; local_get cursor; local_get from;
      i32_const String_layout.text_offset; num I32_add; local_get written; Wasm_instr.Memory_copy;
      local_get cursor; local_get written; num I32_add; local_set cursor ]
  in
  instructions [
    [ local_get array; num I32_wrap_i64; local_tee written; load_items; local_set items;
      local_get written; load_low_word Memory_layout.record_length_offset; local_set length;
      local_get separator; num I32_wrap_i64; local_set gap ];
    (* The separators' counts: length - 1 of each, none for no items. *)
    [ local_get length; if_; local_get length; i32_const 1; num I32_sub; local_tee at; local_get gap;
      count_word; num I32_mul; local_set bytes; local_get at; local_get gap; units_word;
      num I32_wrap_i64; num I32_mul; local_set units; Wasm_instr.End ];
    walk [ local_get bytes; local_get item; count_word; num I32_add; local_set bytes;
           local_get units; local_get item; units_word; num I32_wrap_i64; num I32_add; local_set units ];
    Strings_runtime.block_size_instructions [ local_get bytes ];
    [ call allocate; local_tee made; local_get bytes; num I64_extend_i32_u;
      store_record_word String_layout.bytes_offset; local_get made; local_get units;
      num I64_extend_i32_u; store_record_word String_layout.units_offset ];
    text made;
    [ local_set cursor ];
    walk (instructions [ [ local_get at; if_ ]; copied gap; [ Wasm_instr.End ]; copied item ]);
    [ local_get made; num I64_extend_i32_u; i64_const String_layout.tag_bits; num I64_or ];
  ]

(* Arrays.roc's routines by name; Runtime places each at its offset. *)
type routines = {
  new_array : Runtime_routine.t;
  item : Runtime_routine.t;
  store : Runtime_routine.t;
  push : Runtime_routine.t;
  value_item : Runtime_routine.t;
  value_store : Runtime_routine.t;
  value_push : Runtime_routine.t;
  byte_item : Runtime_routine.t;
  byte_store : Runtime_routine.t;
  byte_push : Runtime_routine.t;
  reserve : Runtime_routine.t;
  join : Runtime_routine.t;
  word_item : Runtime_routine.t;
  word_store : Runtime_routine.t;
  word_push : Runtime_routine.t;
}

let i32s n = List.init n (fun _ -> Value_type.I32)

(* The routines, given the function indexes of the four pushes, allocate
   and whether the growths free. *)
let routines ~push ~value_push ~byte_push ~word_push ~allocate ~free =
  let routine parameters results locals body : Runtime_routine.t =
    { signature = { parameters; results }; locals; body }
  in
  let load_value = load Memory_access.I64_load ~align:3 ~offset:0 in
  {
    new_array = routine [ I32; I32; I32 ] [ I64 ] (i32s 4) (new_instructions allocate);
    item = routine [ I64; F64 ] [ F64 ] [ I32 ]
        (reading_instructions ~shift:value_shift ~load_item:(load Memory_access.F64_load ~align:3 ~offset:0));
    store = routine [ I64; F64; F64 ] [ F64 ] [ I32 ]
        (storing_instructions ~store_item:numbers_stored ~push ~shift:value_shift);
    push = routine [ I64; F64 ] [ F64 ] (i32s 6)
        (appending_instructions ~store_item:numbers_stored ~allocate ~free ~shift:value_shift ~grown:items_code);
    value_item = routine [ I64; F64 ] [ I64 ] [ I32 ] (reading_instructions ~shift:value_shift ~load_item:load_value);
    value_store = routine [ I64; F64; I64 ] [ I64 ] [ I32 ]
        (storing_instructions ~store_item:values_stored ~push:value_push ~shift:value_shift);
    value_push = routine [ I64; I64 ] [ F64 ] (i32s 6)
        (appending_instructions ~store_item:values_stored ~allocate ~free ~shift:value_shift ~grown:items_code);
    byte_item = routine [ I64; F64 ] [ I32 ] [ I32 ]
        (reading_instructions ~shift:byte_shift ~load_item:(load Memory_access.I32_load8_u ~align:0 ~offset:0));
    byte_store = routine [ I64; F64; I32 ] [ I32 ] [ I32 ]
        (storing_instructions ~store_item:bytes_stored ~push:byte_push ~shift:byte_shift);
    byte_push = routine [ I64; I32 ] [ F64 ] (i32s 6)
        (appending_instructions ~store_item:bytes_stored ~allocate ~free ~shift:byte_shift ~grown:raw_items_code);
    reserve = routine [ I64; I64; I32 ] [] (i32s 6) (reserving_instructions ~allocate ~free);
    join = routine [ I64; I64 ] [ I64 ] (i32s 10) (joining_instructions allocate);
    word_item = routine [ I64; F64 ] [ I64 ] [ I32 ] (reading_instructions ~shift:value_shift ~load_item:load_value);
    word_store = routine [ I64; F64; I64 ] [ I64 ] [ I32 ]
        (storing_instructions ~store_item:values_stored ~push:word_push ~shift:value_shift);
    word_push = routine [ I64; I64 ] [ F64 ] (i32s 6)
        (appending_instructions ~store_item:values_stored ~allocate ~free ~shift:value_shift ~grown:raw_items_code);
  }
