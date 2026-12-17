(* The runtime's Maps and Sets (the city-maps design, carried from
   roc-js-interpreter's wasm/MAPS.md, D1 to D7): a group a module gets after
   String_reads' (which a module with Maps always carries, so every index is
   fixed while its codes are lowered), each routine its body where a code
   calls it and its stub where none does.

   A Map or a Set is a record in a block of its own (kind code 22, 56 bytes
   asked, a 64-byte block), its value the record's address NaN-boxed under
   the tag 0xFFFE:

     0   size, an i64: the live entries (`.size` is this load)
     8   used: the entries written, deleted ones among them (an i32)
     16  the entries' address (0 until the first insert)
     24  the buckets' address (0 until the first insert)
     32  shift: 64 less log2 of the bucket count (Roc's `shifts`)
     40  room: the entries allowed before growth, the buckets * 4 / 5

   Entries (a block of kind code 23, its header's low word the bytes asked)
   are dense, in insertion order: a Map's 16 bytes (the key word, then the
   value word, kept as an array's item is, Item_layout), a Set's 8 (the key
   alone, as Roc's Set is Dict(item, {})). A key word is a string's boxed
   value or an integer's i64. A deleted entry keeps its place, its key word
   a tombstone (0 for a string, which no boxed string is; i64's least for an
   integer, outside kava's +-(2^53 - 1)), so a walk by place is exact under
   any set or delete inside it: new keys come last and are visited, deleted
   ones are skipped. Tombstones are never reclaimed (the design's section 4:
   no compaction in this lane). Lower_maps relies on it: an insert always
   takes a new entry, so a moved used count is how it knows a string key was
   inserted and takes a unit of it (String_counts). A compaction must have
   slot answer "inserted" instead.

   Buckets (a block of its own with no header: the bucket count * 8 bytes,
   a power of two) are Roc's index (15177e9, its Dict): each 8 bytes, the
   distance plus one times 256 plus the hash's low byte, then the entry's
   number; 0 is empty. A key's home is the hash's top bits (hash >> shift).
   A probe compares whole words; at an equal word it compares keys; it
   stops, missing, at the first word below its own. An insert places its
   bucket where the probe stopped and moves the run after it on, each
   distance plus 1, to the next empty bucket. A delete moves back the
   buckets after it while their distance is 2 or more. Growth comes on the
   insert of a missing key when used reaches room: the buckets double (the
   first insert makes 8, room 6), the entries are copied in order to a
   block reserved to the new room (Roc's List.reserve), tombstones kept in
   place, and every live key is hashed again into the new buckets, then
   the key is found again before it is placed (Roc's second hash).

   The hash is Roc's (src/builtins/hash.zig): wyhash with 64-bit multiplies
   folded from their 128-bit product (mum; its high half is
   Number_shortest.high_product), two passes. A string's first pass hashes
   the domain byte 0x10, its count of UTF-8 bytes as a little-endian u64
   (String_layout's word at offset 0, never the UTF-16 count at 8), then
   its bytes (from offset 16); an integer's the domain byte 0x0a, the count
   8 as a u64, then its 8 bytes. The finish hashes 0xff and a zero u64,
   seeded with the first pass. The seed is one constant, as Roc's is on
   wasm for a build. An i32 key is hashed as its i64 (Roc would hash 4
   bytes; no corpus program keys by an i32). *)

open Runtime_instr
open Numeric_op

let record_code = 22
let entries_code = 23
let collection_tag = 0xFFFE
let tag_bits = Arrays_runtime.header_bits collection_tag
let header = Memory_layout.heap_header_bytes

(* The record's words, by offset from its address. *)
let size_offset = 0
let used_offset = 8
let entries_offset = 16
let buckets_offset = 24
let shift_offset = 32
let room_offset = 40
(* texts: which of its words are counted strings (the string-counts
   design), which Lower writes after new in a module that counts:
   texts_keys for a string key, texts_values for a string value, and
   texts_set for a Set's 8-byte entries; 0 for none. release drops each
   live one (Frees_runtime's text_dropped). *)
let texts_offset = 48
let texts_keys = 1
let texts_values = 2
let texts_set = 4

(* The record's bytes asked, and its block's whole bytes (a power of two,
   so its free files it under the class allocate takes it from). *)
let record_asked = 56
let record_block = 64

(* Roc's constants (15177e9's dict_ constants): 8 buckets first, a distance step of
   256 in a bucket's word, its low byte the fingerprint. *)
let initial_shift = 61
let first_buckets = 8
let dist_inc = 256
let fingerprint_mask = 255
let bucket_bytes = 8

(* A distance of 2 or more: a bucket a delete moves back. *)
let moved_back_least = 2 * dist_inc

(* Wyhash's primes and Roc's domain bytes. *)
let primes = [| 0xa0761d6478bd642fL; 0xe7037ed1a0b428dbL; 0x8ebc6af09c88c6e3L; 0x589965cc75374cc3L; 0x1d8e4e27c47d124fL |]
let text_domain = 0x10
let whole_domain = 0x0a

(* The bytes before a string's text in its framed stream: the domain byte
   and the u64 count. *)
let frame_bytes = 9

(* The seed every hash starts from: one constant, as Roc's
   dict_pseudo_seed is for a wasm build (a function's address with bit 63
   set). *)
let seed = 0x8000000000000001L

(* A key's kind and an entry's stride: a Map's entries are 16 bytes, a
   Set's 8. *)
type key = Text | Whole
type variant = { key : key; stride : int }

let map_stride = 16
let set_stride = 8

(* The group's order: six routines, then four for each variant. *)
let new_routine = 0
let release_routine = 1
let hash_text_routine = 2
let hash_whole_routine = 3
let framed_read_routine = 4
let small_read_routine = 5
let first_variant_routine = 6
let find_offset = 0
let slot_offset = 1
let remove_offset = 2
let grow_offset = 3
let variant_routines = 4

let variants = [| { key = Text; stride = map_stride }; { key = Text; stride = set_stride }; { key = Whole; stride = map_stride }; { key = Whole; stride = set_stride } |]

let variant_number (v : variant) =
  match v.key, v.stride = map_stride with
  | Text, true -> 0
  | Text, false -> 1
  | Whole, true -> 2
  | Whole, false -> 3

let routine (v : variant) offset = first_variant_routine + (variant_routines * variant_number v) + offset

let count = first_variant_routine + (variant_routines * Array.length variants)

let names =
  Array.init count (fun i ->
      if i < first_variant_routine then
        [| "map_new"; "map_release"; "map_hash_text"; "map_hash_whole"; "map_framed_read"; "map_small_read" |].(i)
      else
        let v = variants.((i - first_variant_routine) / variant_routines) in
        let owner = if v.stride = map_stride then "map" else "set" in
        let key = match v.key with Text -> "text" | Whole -> "whole" in
        let what = [| "find"; "slot"; "remove"; "grow" |].((i - first_variant_routine) mod variant_routines) in
        Printf.sprintf "%s_%s_%s" owner what key)

let tombstone = function Text -> 0L | Whole -> Int64.min_int

let load32 offset = load Memory_access.I32_load ~align:2 ~offset
let store32 offset = store Memory_access.I32_store ~align:2 ~offset
let load64 offset = load Memory_access.I64_load ~align:3 ~offset
let store64 offset = store Memory_access.I64_store ~align:3 ~offset
let byte_at offset = load Memory_access.I32_load8_u ~align:0 ~offset

(* The function indexes the group's bodies call. *)
type calls = {
  first : int;  (* the group's first routine *)
  allocate : int;
  free : Arrays_runtime.frees;
  equal : int;  (* Strings' equal(a, b) of two boxed strings *)
  text_dropped : int;  (* Frees_runtime's text_dropped(at): a string's holder dropped *)
  high_product : int;  (* Number_shortest's high 64 bits of a 64-by-64 product *)
}

let own calls offset = call (calls.first + offset)

(* mum(a, b) of the two values [a] and [b] push, through the i64 locals
   [ta] and [tb]: the 128-bit product's halves xor-ed. *)
let mum calls ~ta ~tb a b =
  instructions [ a; [ local_set ta ]; b; [ local_set tb ];
                 [ local_get ta; local_get tb; num I64_mul; local_get ta; local_get tb; call calls.high_product; num I64_xor ] ]

(* mix0 and mix1 of [a], [b] and the seed in local [s]. *)
let mixed calls ~ta ~tb ~s ~low ~high a b =
  mum calls ~ta ~tb
    (instructions [ a; [ local_get s; num I64_xor; i64_const primes.(low); num I64_xor ] ])
    (instructions [ b; [ local_get s; num I64_xor; i64_const primes.(high); num I64_xor ] ])

let mix0 calls ~ta ~tb ~s a b = mixed calls ~ta ~tb ~s ~low:0 ~high:1 a b
let mix1 calls ~ta ~tb ~s a b = mixed calls ~ta ~tb ~s ~low:2 ~high:3 a b

(* The finish pass of the first pass's hash in local [h] (seeded with it),
   hash.zig's hasher_finish: its 9 bytes, 0xff and a zero u64, are case 9
   of final: mix0 of 0xff << 32 (their swapped first 8) and 0 (the 9th),
   then mum of that xor 9 and the last prime. Leaves the hash. *)
let finished calls ~ta ~tb ~h =
  mum calls ~ta ~tb
    (instructions [ mix0 calls ~ta ~tb ~s:h [ i64_const 0xFF00000000L ] [ i64_const 0L ];
                    [ i64_const 9L; num I64_xor ] ])
    [ i64_const primes.(4) ]

(* hash_whole(v): the 17 bytes 0x0a, 8 as a u64, v's 8 bytes are case 17
   of final: mix0 of the swapped words at 0 (0x080a << 32) and at 8 (v's
   low three bytes past a zero, then its next four) xor mix1 of v's top
   byte and the last prime; then mum of that xor 17 and the last prime;
   then the finish. *)
let hash_whole_instructions calls =
  let v = 0 and s = 1 and ta = 2 and tb = 3 and t1 = 4 in
  instructions [
    [ i64_const seed; local_set s ];
    mix0 calls ~ta ~tb ~s
      [ i64_const 0x0000080A00000000L ]
      [ local_get v; i64_const 0xFFFFFFL; num I64_and; i64_const 40L; num I64_shl;
        local_get v; i64_const 24L; num I64_shr_u; i64_const 0xFFFFFFFFL; num I64_and; num I64_or ];
    [ local_set t1 ];
    mix1 calls ~ta ~tb ~s [ local_get v; i64_const 56L; num I64_shr_u ] [ i64_const primes.(4) ];
    [ local_get t1; num I64_xor; local_set s ];
    mum calls ~ta ~tb [ local_get s; i64_const 17L; num I64_xor ] [ i64_const primes.(4) ];
    [ local_set s ];
    finished calls ~ta ~tb ~h:s;
  ]

(* framed_read(text, s, w): the w bytes (1, 2, 4 or 8), little-endian, at
   place s of the string's framed stream: 0x10, its count of bytes as a
   u64, then its bytes. Past the frame, a load of the text (each read
   exactly w bytes, so nothing past the string's block is touched); inside
   it, byte by byte. *)
let framed_read_instructions =
  let text = 0 and s = 1 and w = 2 and v = 3 and i = 4 and j = 5 and n = 6 in
  let text_place = [ local_get text; local_get s; num I32_add ] in
  let text_offset = String_layout.text_offset - frame_bytes in
  instructions [
    [ local_get s; i32_const frame_bytes; num I32_ge_u; if_ ];
    [ local_get w; i32_const 8; num I32_eq; if_ ];
    text_place;
    [ load Memory_access.I64_load ~align:0 ~offset:text_offset; Wasm_instr.Return; Wasm_instr.End ];
    [ local_get w; i32_const 4; num I32_eq; if_ ];
    text_place;
    [ load Memory_access.I32_load ~align:0 ~offset:text_offset; num I64_extend_i32_u; Wasm_instr.Return; Wasm_instr.End ];
    [ local_get w; i32_const 2; num I32_eq; if_ ];
    text_place;
    [ byte_at text_offset ];
    text_place;
    [ byte_at (text_offset + 1); i32_const 8; num I32_shl; num I32_or; num I64_extend_i32_u; Wasm_instr.Return; Wasm_instr.End ];
    text_place;
    [ byte_at text_offset; num I64_extend_i32_u; Wasm_instr.Return; Wasm_instr.End ];
    (* Inside the frame: each byte by its place. *)
    (* The count of bytes is the word's low i32: its high half is the
       string's count of holders (Frees_runtime's counts). *)
    [ local_get text; load Memory_access.I64_load32_u ~align:2 ~offset:String_layout.bytes_offset; local_set n; i64_const 0L; local_set v; i32_const 0; local_set i ];
    [ block; loop; local_get i; local_get w; num I32_ge_u; Wasm_instr.Br_if 1 ];
    [ local_get s; local_get i; num I32_add; local_tee j; num I32_eqz;
      Wasm_instr.If (Block_type.Value Value_type.I64); i64_const (Int64.of_int text_domain); Wasm_instr.Else;
      local_get j; i32_const frame_bytes; num I32_lt_u;
      Wasm_instr.If (Block_type.Value Value_type.I64);
      local_get n; local_get j; i32_const 1; num I32_sub; i32_const 3; num I32_shl; num I64_extend_i32_u; num I64_shr_u;
      i64_const 0xFFL; num I64_and;
      Wasm_instr.Else; local_get text; local_get j; num I32_add; byte_at text_offset; num I64_extend_i32_u;
      Wasm_instr.End; Wasm_instr.End ];
    [ local_get i; i32_const 3; num I32_shl; num I64_extend_i32_u; num I64_shl; local_get v; num I64_or; local_set v ];
    [ local_get i; i32_const 1; num I32_add; local_set i; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    [ local_get v ];
  ]

(* small_read(text, s, k): hash.zig's read of k bytes (1 to 8) at place s
   in final's cases: from 4, the u32 at s shifted up by the bytes past it,
   or-ed with what the rest gives (0; a byte; a u16; a u16 shifted up past
   a byte; a u32); 8 is read_8bytes_swapped. *)
let small_read_instructions calls =
  let text = 0 and s = 1 and k = 2 and high = 3 and base = 4 and j = 5 in
  let framed at width = instructions [ [ local_get text ]; at; [ i32_const width; own calls framed_read_routine ] ] in
  let answered rest = instructions [ [ local_get high ]; rest; [ num I64_or; Wasm_instr.Return; Wasm_instr.End ] ] in
  instructions [
    [ i64_const 0L; local_set high; local_get s; local_set base; local_get k; local_set j ];
    [ local_get k; i32_const 4; num I32_ge_u; if_ ];
    framed [ local_get s ] 4;
    [ local_get k; i32_const 4; num I32_sub; i32_const 3; num I32_shl; num I64_extend_i32_u; num I64_shl; local_set high;
      local_get s; i32_const 4; num I32_add; local_set base; local_get k; i32_const 4; num I32_sub; local_set j; Wasm_instr.End ];
    [ local_get j; i32_const 1; num I32_eq; if_ ];
    answered (framed [ local_get base ] 1);
    [ local_get j; i32_const 2; num I32_eq; if_ ];
    answered (framed [ local_get base ] 2);
    [ local_get j; i32_const 3; num I32_eq; if_ ];
    answered (instructions [ framed [ local_get base ] 2; [ i64_const 8L; num I64_shl ];
                             framed [ local_get base; i32_const 2; num I32_add ] 1; [ num I64_or ] ]);
    [ local_get j; i32_const 4; num I32_eq; if_ ];
    answered (framed [ local_get base ] 4);
    [ local_get high ];
  ]

(* hash_text(s): wyhash of the string's framed stream (32 bytes a round,
   then final's case by the bytes left), then mum of that xor the stream's
   length and the last prime, then the finish. *)
let hash_text_instructions calls =
  let boxed = 0 and text = 1 and length = 2 and off = 3 and left = 4 in
  let s = 5 and ta = 6 and tb = 7 and t1 = 8 and t2 = 9 in
  let framed at = [ local_get text; local_get off; i32_const at; num I32_add; i32_const 8; own calls framed_read_routine ] in
  let small at k = instructions [ [ local_get text; local_get off; i32_const at; num I32_add ]; k; [ own calls small_read_routine ] ] in
  let mix0 = mix0 calls ~ta ~tb ~s and mix1 = mix1 calls ~ta ~tb ~s in
  instructions [
    [ local_get boxed; num I32_wrap_i64; local_tee text; load32 String_layout.bytes_offset; i32_const frame_bytes; num I32_add;
      local_set length; i32_const 0; local_set off; i64_const seed; local_set s ];
    (* The rounds of 32 bytes. *)
    [ block; loop; local_get length; local_get off; num I32_sub; i32_const 32; num I32_lt_u; Wasm_instr.Br_if 1 ];
    mix0 (framed 0) (framed 8);
    [ local_set t1 ];
    mix1 (framed 16) (framed 24);
    [ local_get t1; num I64_xor; local_set s; local_get off; i32_const 32; num I32_add; local_set off; Wasm_instr.Br 0;
      Wasm_instr.End; Wasm_instr.End ];
    (* final, by the bytes left: none, up to 8, up to 16, up to 24, up to 31. *)
    [ local_get length; local_get off; num I32_sub; local_tee left; if_ ];
    [ local_get left; i32_const 8; num I32_le_u; if_ ];
    mix0 (small 0 [ local_get left ]) [ i64_const primes.(4) ];
    [ local_set s; Wasm_instr.Else ];
    [ local_get left; i32_const 16; num I32_le_u; if_ ];
    mix0 (small 0 [ i32_const 8 ]) (small 8 [ local_get left; i32_const 8; num I32_sub ]);
    [ local_set s; Wasm_instr.Else ];
    mix0 (small 0 [ i32_const 8 ]) (small 8 [ i32_const 8 ]);
    [ local_set t1; local_get left; i32_const 24; num I32_le_u; if_ ];
    mix1 (small 16 [ local_get left; i32_const 16; num I32_sub ]) [ i64_const primes.(4) ];
    [ local_set t2; Wasm_instr.Else ];
    mix1 (small 16 [ i32_const 8 ]) (small 24 [ local_get left; i32_const 24; num I32_sub ]);
    [ local_set t2; Wasm_instr.End; local_get t1; local_get t2; num I64_xor; local_set s ];
    [ Wasm_instr.End; Wasm_instr.End; Wasm_instr.End ];
    mum calls ~ta ~tb [ local_get s; local_get length; num I64_extend_i32_u; num I64_xor ] [ i64_const primes.(4) ];
    [ local_set s ];
    finished calls ~ta ~tb ~h:s;
  ]

(* The key in local [key], hashed by its kind. *)
let hashed calls (v : variant) ~key =
  [ local_get key; own calls (match v.key with Text -> hash_text_routine | Whole -> hash_whole_routine) ]

(* 1 when the key word on the stack (into local [k]) is the key in local
   [key]: an integer's i64 equal; a string's the same boxed value or, failing
   that, Strings' equal. *)
let key_matched calls (v : variant) ~k ~key =
  match v.key with
  | Whole -> [ local_get key; num I64_eq ]
  | Text ->
      [ local_tee k; local_get key; num I64_eq; Wasm_instr.If (Block_type.Value Value_type.I32); i32_const 1; Wasm_instr.Else;
        local_get k; local_get key; call calls.equal; Wasm_instr.End ]

(* The routines' locals past their two parameters (record, key), by name:
   the hash (i64), a key word (i64), then the probe's i32s. *)
type probe_locals = { h : int; k : int; word : int; idx : int; mask : int; buckets : int; entries : int; b : int; e : int; entry : int; used : int; next : int }

let probe_locals = { h = 2; k = 3; word = 4; idx = 5; mask = 6; buckets = 7; entries = 8; b = 9; e = 10; entry = 11; used = 12; next = 13 }
let probe_local_types = Value_type.[ I64; I64; I32; I32; I32; I32; I32; I32; I32; I32; I32; I32 ]

let record = 0

(* The bucket at place [idx]'s address in the buckets at local [buckets]. *)
let bucket_address ~buckets ~idx = [ local_get buckets; local_get idx; i32_const 3; num I32_shl; num I32_add ]

(* The index read from the record, and the hash in local [h] made the
   probe's start: its home bucket and its word (distance 1, fingerprint). *)
let probe_started (l : probe_locals) =
  [ local_get record; load32 buckets_offset; local_set l.buckets;
    local_get record; load32 entries_offset; local_set l.entries;
    i32_const 1; i32_const 64; local_get record; load32 shift_offset; num I32_sub; num I32_shl; i32_const 1; num I32_sub; local_set l.mask;
    local_get l.h; local_get record; load32 shift_offset; num I64_extend_i32_u; num I64_shr_u; num I32_wrap_i64; local_set l.idx;
    local_get l.h; num I32_wrap_i64; i32_const fingerprint_mask; num I32_and; i32_const dist_inc; num I32_or; local_set l.word ]

(* The probe from its start: at an equal word whose entry holds the key,
   [found] runs (with the entry's address in local [e], the bucket's place in
   [idx]), and must leave the routine; at the first word below the probe's,
   the loop is left, [idx] and [word] where the key would go. *)
let probed calls (v : variant) (l : probe_locals) ~found =
  instructions [
    [ block; loop ];
    bucket_address ~buckets:l.buckets ~idx:l.idx;
    [ load32 0; local_tee l.b; local_get l.word; num I32_eq; if_ ];
    [ local_get l.entries ];
    bucket_address ~buckets:l.buckets ~idx:l.idx;
    [ load32 4; i32_const v.stride; num I32_mul; num I32_add; local_tee l.e; load64 0 ];
    key_matched calls v ~k:l.k ~key:1;
    [ if_ ]; found; [ Wasm_instr.End; Wasm_instr.End ];
    [ local_get l.b; local_get l.word; num I32_lt_u; Wasm_instr.Br_if 1;
      local_get l.word; i32_const dist_inc; num I32_add; local_set l.word;
      local_get l.idx; i32_const 1; num I32_add; local_get l.mask; num I32_and; local_set l.idx;
      Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
  ]

(* Roc's dict_place_and_shift_up: the bucket (word, entry) at place idx, and
   each bucket from there to the next empty one moved one place on, its
   distance plus 1. *)
let placed (l : probe_locals) ~buckets ~mask =
  instructions [
    [ block; loop ];
    bucket_address ~buckets ~idx:l.idx;
    [ load32 0; local_tee l.b; num I32_eqz; if_ ];
    bucket_address ~buckets ~idx:l.idx;
    [ local_get l.word; store32 0 ];
    bucket_address ~buckets ~idx:l.idx;
    [ local_get l.entry; store32 4; Wasm_instr.Br 2; Wasm_instr.End ];
    bucket_address ~buckets ~idx:l.idx;
    [ load32 4; local_set l.next ];
    bucket_address ~buckets ~idx:l.idx;
    [ local_get l.word; store32 0 ];
    bucket_address ~buckets ~idx:l.idx;
    [ local_get l.entry; store32 4;
      local_get l.b; i32_const dist_inc; num I32_add; local_set l.word; local_get l.next; local_set l.entry;
      local_get l.idx; i32_const 1; num I32_add; local_get mask; num I32_and; local_set l.idx; Wasm_instr.Br 0;
      Wasm_instr.End; Wasm_instr.End ];
  ]

(* find(record, key): the entry's address, or 0. *)
let find_instructions calls (v : variant) =
  let l = probe_locals in
  instructions [
    [ local_get record; load32 buckets_offset; num I32_eqz; if_; i32_const 0; Wasm_instr.Return; Wasm_instr.End ];
    hashed calls v ~key:1;
    [ local_set l.h ];
    probe_started l;
    probed calls v l ~found:[ local_get l.e; Wasm_instr.Return ];
    [ i32_const 0 ];
  ]

(* slot(record, key): the entry holding the key, made (the key stored, the
   value word 0, used and size raised, its bucket placed) when missing;
   growth first when used has reached room, the key then found again. *)
let slot_instructions calls (v : variant) =
  let l = probe_locals in
  let found = [ local_get l.e; Wasm_instr.Return ] in
  instructions [
    hashed calls v ~key:1;
    [ local_set l.h; local_get record; load32 buckets_offset; if_ ];
    probe_started l;
    probed calls v l ~found;
    [ Wasm_instr.End ];
    [ local_get record; load32 used_offset; local_tee l.used; local_get record; load32 room_offset; num I32_eq; if_;
      local_get record; own calls (routine v grow_offset) ];
    probe_started l;
    probed calls v l ~found;
    [ Wasm_instr.End ];
    [ local_get record; load32 entries_offset; local_get l.used; i32_const v.stride; num I32_mul; num I32_add; local_tee l.e;
      local_get 1; store64 0 ];
    (if v.stride = map_stride then [ local_get l.e; i64_const 0L; store64 8 ] else []);
    [ local_get record; local_get l.used; i32_const 1; num I32_add; store32 used_offset;
      local_get record; local_get record; load64 size_offset; i64_const 1L; num I64_add; store64 size_offset;
      local_get l.used; local_set l.entry ];
    placed l ~buckets:l.buckets ~mask:l.mask;
    [ local_get l.e ];
  ]

(* remove(record, key): 1 when the key was there, its bucket taken out (the
   buckets after it moved back while their distance is 2 or more) and its
   entry a tombstone, size lowered; else 0. *)
let remove_instructions calls (v : variant) =
  let l = probe_locals in
  let removed =
    instructions [
      [ block; loop;
        local_get l.idx; i32_const 1; num I32_add; local_get l.mask; num I32_and; local_set l.next ];
      bucket_address ~buckets:l.buckets ~idx:l.next;
      [ load32 0; local_tee l.b; i32_const moved_back_least; num I32_lt_u; Wasm_instr.Br_if 1 ];
      bucket_address ~buckets:l.buckets ~idx:l.idx;
      [ local_get l.b; i32_const dist_inc; num I32_sub; store32 0 ];
      bucket_address ~buckets:l.buckets ~idx:l.idx;
      bucket_address ~buckets:l.buckets ~idx:l.next;
      [ load32 4; store32 4; local_get l.next; local_set l.idx; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
      bucket_address ~buckets:l.buckets ~idx:l.idx;
      [ i64_const 0L; store64 0;
        local_get l.e; i64_const (tombstone v.key); store64 0 ];
      (if v.stride = map_stride then [ local_get l.e; i64_const 0L; store64 8 ] else []);
      [ local_get record; local_get record; load64 size_offset; i64_const 1L; num I64_sub; store64 size_offset;
        i32_const 1; Wasm_instr.Return ];
    ]
  in
  instructions [
    [ local_get record; load32 buckets_offset; num I32_eqz; if_; i32_const 0; Wasm_instr.Return; Wasm_instr.End ];
    hashed calls v ~key:1;
    [ local_set l.h ];
    probe_started l;
    probed calls v l ~found:removed;
    [ i32_const 0 ];
  ]

(* A block freed by its header (the bytes asked in its low word), its
   address [header] bytes past the block in local [at]. *)
let header_freed calls ~at =
  match calls.free with
  | Arrays_runtime.Kept -> []
  | Freeing free ->
      [ local_get at; i32_const header; num I32_sub; local_get at; i32_const header; num I32_sub; load32 0;
        i32_const header; num I32_add; call free ]

(* The buckets at [buckets], of the count 2^(64 - shift) the record's shift
   word gives, freed. *)
let buckets_freed calls ~buckets ~shift =
  match calls.free with
  | Arrays_runtime.Kept -> []
  | Freeing free ->
      [ local_get buckets; i32_const bucket_bytes; i32_const 64; local_get shift; num I32_sub; num I32_shl; call free ]

(* grow(record): the buckets doubled (8 at the first), room their 4/5; the
   entries copied in order to a block reserved to the new room, the old
   blocks freed; each live entry's key hashed into the new buckets, in
   order, by the insert's placement. *)
let grow_instructions calls (v : variant) =
  let l = probe_locals in
  (* Past the probe's locals: the counts and the blocks. *)
  let count = 14 and shift = 15 and room = 16 and old_entries = 17 and old_buckets = 18 and asked = 19 and i = 20 in
  instructions [
    [ local_get record; load32 buckets_offset; local_tee old_buckets; num I32_eqz; if_;
      i32_const first_buckets; local_set count; i32_const initial_shift; local_set shift; Wasm_instr.Else;
      local_get record; load32 shift_offset; local_tee shift; i32_const 1; num I32_sub; local_set shift;
      i32_const 1; i32_const 64; local_get shift; num I32_sub; num I32_shl; local_set count; Wasm_instr.End ];
    [ local_get count; i32_const 4; num I32_mul; i32_const 5; num I32_div_u; local_set room ];
    (* The entries' block: the least power of two holding the header and
       room entries. *)
    [ i32_const 1; i32_const 32; local_get room; i32_const v.stride; num I32_mul; i32_const header; num I32_add;
      i32_const 1; num I32_sub; num I32_clz; num I32_sub; num I32_shl; local_tee asked; call calls.allocate; local_tee l.entries;
      i64_const (Arrays_runtime.header_bits entries_code); local_get asked; i32_const header; num I32_sub; num I64_extend_i32_u;
      num I64_or; store64 0; local_get l.entries; i32_const header; num I32_add; local_set l.entries ];
    [ local_get record; load32 used_offset; local_set l.used; local_get record; load32 entries_offset; local_tee old_entries; if_;
      local_get l.entries; local_get old_entries; local_get l.used; i32_const v.stride; num I32_mul; Wasm_instr.Memory_copy ];
    header_freed calls ~at:old_entries;
    [ Wasm_instr.End ];
    [ local_get old_buckets; if_ ];
    (* The old buckets' count is twice the new shift's past it. *)
    [ local_get shift; i32_const 1; num I32_add; local_set l.next ];
    buckets_freed calls ~buckets:old_buckets ~shift:l.next;
    [ Wasm_instr.End ];
    (* The new buckets, zeroed. *)
    [ local_get count; i32_const 3; num I32_shl; local_tee asked; call calls.allocate; local_set l.buckets;
      i32_const 0; local_set i; block; loop; local_get i; local_get asked; num I32_ge_u; Wasm_instr.Br_if 1;
      local_get l.buckets; local_get i; num I32_add; i64_const 0L; store64 0;
      local_get i; i32_const 8; num I32_add; local_set i; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    [ local_get record; local_get l.entries; store32 entries_offset; local_get record; local_get l.buckets; store32 buckets_offset;
      local_get record; local_get shift; store32 shift_offset; local_get record; local_get room; store32 room_offset;
      local_get count; i32_const 1; num I32_sub; local_set l.mask ];
    (* Each live key placed again, in order. *)
    [ i32_const 0; local_set i; block; loop; local_get i; local_get l.used; num I32_ge_u; Wasm_instr.Br_if 1;
      local_get l.entries; local_get i; i32_const v.stride; num I32_mul; num I32_add; load64 0; local_tee l.k;
      i64_const (tombstone v.key); num I64_ne; if_ ];
    [ local_get l.k; own calls (match v.key with Text -> hash_text_routine | Whole -> hash_whole_routine); local_set l.h ];
    [ local_get l.h; local_get shift; num I64_extend_i32_u; num I64_shr_u; num I32_wrap_i64; local_set l.idx;
      local_get l.h; num I32_wrap_i64; i32_const fingerprint_mask; num I32_and; i32_const dist_inc; num I32_or; local_set l.word ];
    [ block; loop ];
    bucket_address ~buckets:l.buckets ~idx:l.idx;
    [ load32 0; local_get l.word; num I32_lt_u; Wasm_instr.Br_if 1;
      local_get l.word; i32_const dist_inc; num I32_add; local_set l.word;
      local_get l.idx; i32_const 1; num I32_add; local_get l.mask; num I32_and; local_set l.idx; Wasm_instr.Br 0;
      Wasm_instr.End; Wasm_instr.End ];
    [ local_get i; local_set l.entry ];
    placed l ~buckets:l.buckets ~mask:l.mask;
    [ Wasm_instr.End; local_get i; i32_const 1; num I32_add; local_set i; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
  ]

(* new(): the record's block, its header, its six words 0; the boxed
   record. *)
let new_instructions calls =
  let block_local = 0 and at = 1 in
  instructions [
    [ i32_const record_block; call calls.allocate; local_tee block_local;
      i64_const (Int64.add (Arrays_runtime.header_bits record_code) (Int64.of_int record_asked)); store64 0;
      local_get block_local; i32_const header; num I32_add; local_set at ];
    List.concat_map (fun offset -> [ local_get at; i64_const 0L; store64 offset ])
      [ size_offset; used_offset; entries_offset; buckets_offset; shift_offset; room_offset; texts_offset ];
    [ local_get at; num I64_extend_i32_u; i64_const tag_bits; num I64_or ];
  ]

(* release(record): its counted strings dropped (its texts word: each
   entry's key word, a tombstone's 0 dropping nothing, and a Map's value
   word), then its entries' block, its buckets and its own block freed; a
   record of 0 (a site's slot never set) is skipped. A Map's other values
   are never freed by it (an array's rule). Locals 4 the texts word, 5 the
   entry, 6 the entries' end. *)
(* The counted strings of the Map or Set whose record's address is in
   local [at] dropped, by its texts word: each entry's key word (a
   tombstone's 0 drops nothing) and a Map's value word (a delete sets it 0),
   through [text_dropped]; locals [texts], [entry] and [stop] its i32s.
   The one home of the walk, for release and Owned_release's. *)
let texts_dropped_instructions ~text_dropped ~at ~texts ~entry ~stop =
  (* select takes its first when the test is not 0: a Set's 8 bytes. *)
  let stride = [ i32_const set_stride; i32_const map_stride; local_get texts; i32_const texts_set; num I32_and; Wasm_instr.Select ] in
  let dropped_if bit offset =
    [ local_get texts; i32_const bit; num I32_and; if_; local_get entry; load64 offset; num I32_wrap_i64; call text_dropped; Wasm_instr.End ]
  in
  instructions [
    [ local_get at; load32 texts_offset; local_tee texts; local_get at; load32 entries_offset; local_tee entry; num I32_eqz; num I32_eqz; num I32_and; if_;
      local_get entry; local_get at; load32 used_offset ];
    stride;
    [ num I32_mul; num I32_add; local_set stop;
      block; loop; local_get entry; local_get stop; num I32_ge_u; Wasm_instr.Br_if 1 ];
    dropped_if texts_keys 0;
    dropped_if texts_values 8;
    [ local_get entry ];
    stride;
    [ num I32_add; local_set entry; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End; Wasm_instr.End ];
  ]

let release_instructions calls =
  let at = 0 and entries = 1 and buckets = 2 and shift = 3 and texts = 4 and entry = 5 and stop = 6 in
  instructions [
    [ local_get at; num I32_eqz; if_; Wasm_instr.Return; Wasm_instr.End ];
    texts_dropped_instructions ~text_dropped:calls.text_dropped ~at ~texts ~entry ~stop;
    [ local_get at; load32 entries_offset; local_tee entries; if_ ];
    header_freed calls ~at:entries;
    [ Wasm_instr.End; local_get at; load32 buckets_offset; local_tee buckets; if_;
      local_get at; load32 shift_offset; local_set shift ];
    buckets_freed calls ~buckets ~shift;
    [ Wasm_instr.End ];
    header_freed calls ~at;
  ]

(* The routines each routine's body calls, of the group's own. *)
let callees offset =
  if offset = hash_text_routine then [ framed_read_routine; small_read_routine ]
  else if offset = small_read_routine then [ framed_read_routine ]
  else if offset < first_variant_routine then []
  else
    let v = variants.((offset - first_variant_routine) / variant_routines) in
    let hash = match v.key with Text -> hash_text_routine | Whole -> hash_whole_routine in
    if (offset - first_variant_routine) mod variant_routines = slot_offset then [ hash; routine v grow_offset ] else [ hash ]

(* Each routine a body is wanted for: those the codes call, and every one
   they reach through the group's own calls. *)
let reached (called : bool array) =
  let wanted = Array.copy called in
  let rec reach offset =
    List.iter (fun callee -> if not wanted.(callee) then begin wanted.(callee) <- true; reach callee end) (callees offset)
  in
  Array.iteri (fun offset is_called -> if is_called then reach offset) called;
  wanted

(* The group's routines, in its order. *)
let routines calls : Runtime_routine.t array =
  let i32s n = List.init n (fun _ -> Value_type.I32) in
  let i64s n = List.init n (fun _ -> Value_type.I64) in
  let shared =
    [| { Runtime_routine.signature = { parameters = []; results = [ I64 ] }; locals = i32s 2; body = new_instructions calls };
       { signature = { parameters = [ I32 ]; results = [] }; locals = i32s 6; body = release_instructions calls };
       { signature = { parameters = [ I64 ]; results = [ I64 ] }; locals = List.init 9 (fun i -> if i < 4 then Value_type.I32 else Value_type.I64);
         body = hash_text_instructions calls };
       { signature = { parameters = [ I64 ]; results = [ I64 ] }; locals = i64s 4; body = hash_whole_instructions calls };
       { signature = { parameters = [ I32; I32; I32 ]; results = [ I64 ] }; locals = Value_type.[ I64; I32; I32; I64 ];
         body = framed_read_instructions };
       { signature = { parameters = [ I32; I32; I32 ]; results = [ I64 ] }; locals = Value_type.[ I64; I32; I32 ];
         body = small_read_instructions calls } |]
  in
  let each (v : variant) =
    [| { Runtime_routine.signature = { parameters = [ I32; I64 ]; results = [ I32 ] }; locals = probe_local_types; body = find_instructions calls v };
       { signature = { parameters = [ I32; I64 ]; results = [ I32 ] }; locals = probe_local_types; body = slot_instructions calls v };
       { signature = { parameters = [ I32; I64 ]; results = [ I32 ] }; locals = probe_local_types; body = remove_instructions calls v };
       { signature = { parameters = [ I32 ]; results = [] }; locals = List.init 20 (fun i -> if i < 3 then Value_type.I64 else Value_type.I32);
         body = grow_instructions calls v } |]
  in
  Array.concat (shared :: Array.to_list (Array.map each variants))
