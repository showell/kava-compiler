(* The runtime's memory layout, one home for its addresses and sizes
   (roc-js-interpreter wasm/roc/Printing.roc's header and constants,
   Strings.roc's free lists, scratch and cut text). The program's string
   constants sit from data_start; the runtime's area follows them:

     0   the iovec fd_write reads: an address and a count, two i32s
     8   the count fd_write answers it wrote, an i32
     12  " " and "\n", console.log's separators
     16  32 bytes a printed number's text is written into
     48  24 bytes NumberText's layout writes digits into, to 72
     72  the exponent NumberText's shortest leaves, an i32
     80  "NaN-Infinity-0", the special numbers' texts
     96  "falsetrue", a boolean's texts
     112 Schubfach's table, 617 entries of 16 bytes, when numbers are
         printed or a trap is reached

   then, in a module with a heap, the allocator's free lists, the scratch
   string, `slice`'s stop text, zeros to 8; the heap starts past it. *)

let data_start = 8

(* The iovec's count, after its address. *)
let iovec_count_offset = 4
let written_offset = 8
let space_offset = 12
let newline_offset = space_offset + 1
let buffer_offset = 16
let exponent_offset = 72
let texts_offset = 80
let booleans_offset = 96
let table_offset = 112

(* The special numbers' texts, as NumberText lays them out at texts_offset. *)
let number_texts = "NaN-Infinity-0"

(* `-0`, the last two bytes of number_texts. *)
let minus_zero_offset = texts_offset + 12

(* Schubfach's table's size in bytes: 617 entries of two 8-byte words. *)
let table_entries = 617
let table_entry_bytes = 16
let table_bytes_count = table_entries * table_entry_bytes

(* The end of the 24 bytes layout writes digits into, last first: the
   exponent's word, just past them. *)
let digits_end_offset = exponent_offset

(* Strings.roc's free lists' table, past the numbered area in a module
   with a heap: a head word for each class k, 0 to 32, the list of blocks
   of 2^k bytes at 4 * k (class 32, a count of 0, is never filled); then the
   floor's word (no block below it is listed or taken), the highest listed
   address's word, and a word kept 0. *)
let free_list_heads = 33
let head_offset class_k = 4 * class_k
let floor_word = head_offset free_list_heads
let high_word = floor_word + 4
let free_lists_bytes = high_word + 8

(* The scratch string after the free lists: a number's text in a string's
   layout, its two words and at most 25 bytes, 8-aligned. *)
let scratch_bytes = 48

(* The stop of a `slice` inside a surrogate pair (Strings.roc's cut_text). *)
let cut_text =
  "wasm: a string's `slice` inside a surrogate pair isn't compiled yet: "
  ^ "`slice` compiles cuts on code-point boundaries"

(* The stop of an allocation the memory can't hold: the heap's next address
   would pass wasm32's 4 GiB, or the engine refused more pages. Ours, not
   the seed's (whose bump wrapped its i32 or hit `unreachable`): kava's
   trap form, to file 2 with its newline. *)
let out_of_memory_text = "kava: out of memory: the heap can't grow past what wasm32's memory holds\n"

(* The area's bytes before the table (Printing.roc's small_area_bytes). *)
let small_area_bytes =
  let b = Buffer.create table_offset in
  Buffer.add_string b (String.make space_offset '\000');
  Buffer.add_string b " \n";
  Buffer.add_string b (String.make (texts_offset - space_offset - 2) '\000');
  Buffer.add_string b number_texts;
  Buffer.add_string b "\000\000";
  Buffer.add_string b "falsetrue";
  Buffer.add_string b (String.make (table_offset - booleans_offset - 9) '\000');
  Buffer.contents b

(* The area's length before the heap's tail: the small area, and the table
   when [table_kept] (NumberText kept, Runtime's number_text_kept). *)
let numbered_area_length ~table_kept =
  String.length small_area_bytes + if table_kept then table_bytes_count else 0

(* Where the free lists' table, the scratch string and the cut text sit,
   counted from the area's address. *)
let free_lists_offset ~table_kept = numbered_area_length ~table_kept
let scratch_offset ~table_kept = free_lists_offset ~table_kept + free_lists_bytes
let cut_offset ~table_kept = scratch_offset ~table_kept + scratch_bytes

let padded_to_8 text = text ^ String.make ((8 - (String.length text mod 8)) mod 8) '\000'

let out_of_memory_offset ~table_kept = cut_offset ~table_kept + String.length (padded_to_8 cut_text)

(* The heap's tail after the numbered area: the free lists, the scratch,
   the cut text and the out-of-memory text, each padded with zeros to 8. *)
let heap_tail_bytes =
  String.make (free_lists_bytes + scratch_bytes) '\000' ^ padded_to_8 cut_text ^ padded_to_8 out_of_memory_text

(* The area's whole length (Printing.runtime's area_bytes' length). *)
let area_length ~heap ~table_kept =
  numbered_area_length ~table_kept + if heap then String.length heap_tail_bytes else 0

(* The area's bytes, given the table's bytes (Number_text.table_bytes),
   which it holds when [table_kept]. *)
let area_bytes ~heap ~table_kept ~table =
  let numbered = if table_kept then small_area_bytes ^ table else small_area_bytes in
  if heap then numbered ^ heap_tail_bytes else numbered

(* A heap block's header (js-x86's): the block's kind code in its top 16
   bits and the bytes asked in the low 47, 8 bytes before the record. *)
let heap_header_bytes = 8
let kind_code_shift = 48

(* An array's record, which its value points at: its length, its capacity
   and its items' address, 8 bytes each, then room for its first items
   (inline_room past the record), at least least_room bytes. *)
let record_length_offset = 0
let record_capacity_offset = 8
let record_items_offset = 16
let inline_room = 24
let least_room = 32

(* An object's record (Objects_runtime): three words, its count of keys,
   its capacity and its entries' address (at record_items_offset, as an
   array's), then room for its entries; an entry is 16 bytes, its key's
   address and its boxed value. Objects.roc's record had two words more, a
   table's address and the count it covers, always 0 here: every key is
   found at compile time. *)
let object_record_bytes = 24
let entry_bytes = 16
let entry_shift = 4
