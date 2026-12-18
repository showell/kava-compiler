let data_start = 8

let iovec_count_offset = 4
let written_offset = 8
let space_offset = 12
let newline_offset = space_offset + 1
let buffer_offset = 16
let exponent_offset = 72
let texts_offset = 80
let booleans_offset = 96
let table_offset = 112

let number_texts = "NaN-Infinity-0"

let minus_zero_offset = texts_offset + 12

let table_entries = 617
let table_entry_bytes = 16
let table_bytes_count = table_entries * table_entry_bytes

let digits_end_offset = exponent_offset

let free_list_heads = 33
let head_offset class_k = 4 * class_k
let floor_word = head_offset free_list_heads
let high_word = floor_word + 4
let free_lists_bytes = high_word + 8

let scratch_bytes = 48

let cut_text = Stop_texts.slice_inside_pair

let out_of_memory_text = Stop_texts.out_of_memory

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

let numbered_area_length ~table_kept =
  String.length small_area_bytes + if table_kept then table_bytes_count else 0

let free_lists_offset ~table_kept = numbered_area_length ~table_kept
let scratch_offset ~table_kept = free_lists_offset ~table_kept + free_lists_bytes
let cut_offset ~table_kept = scratch_offset ~table_kept + scratch_bytes

let padded_to_8 text = text ^ String.make ((8 - (String.length text mod 8)) mod 8) '\000'

let out_of_memory_offset ~table_kept = cut_offset ~table_kept + String.length (padded_to_8 cut_text)

let heap_tail_bytes =
  String.make (free_lists_bytes + scratch_bytes) '\000' ^ padded_to_8 cut_text ^ padded_to_8 out_of_memory_text

let area_length ~heap ~table_kept =
  numbered_area_length ~table_kept + if heap then String.length heap_tail_bytes else 0

let area_bytes ~heap ~table_kept ~table =
  let numbered = if table_kept then small_area_bytes ^ table else small_area_bytes in
  if heap then numbered ^ heap_tail_bytes else numbered

let heap_header_bytes = 8
let kind_code_shift = 48

let record_length_offset = 0
let record_capacity_offset = 8
let record_items_offset = 16
let inline_room = 24
let least_room = 32

let object_record_bytes = 24
let entry_bytes = 16
let entry_shift = 4
