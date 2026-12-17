(* The runtime's string methods that make new text from a whole string
   (city's F2): trim, the ASCII case mappings, repeat, padEnd, replaceAll and
   split. Ours, not a port: roc-js-interpreter's wasm runtime has none, so
   no Roc oracle holds their bytes; node over the strip holds what they
   answer (oracles/wasm/extra/string-methods*.kava). A group a module gets
   after String_reads' (Program_module), only where a code calls one; a
   module that calls one gets String_reads' group too, so each routine's
   index is one fixed fact.

   Each answer is a fresh string (or a fresh array of fresh strings), never
   the receiver itself, so a site's release (Escapes' Remade and Split) frees
   only what the routine made. Where the VM (vm/string_rules.ml, kava's
   reference) stops with "unsupported: ...", the routine stops through the
   trap routine with the text the lowering hands it, (address, length), the
   VM's text with its line note, so a module never answers what node
   wouldn't. *)

open Runtime_instr
open Numeric_op

(* The routines' order in their group, and their names. *)
let trim_routine = 0
let cased_routine = 1
let repeat_routine = 2
let pad_end_routine = 3
let replace_all_routine = 4
let split_routine = 5

let names = [| "string_trim"; "string_cased"; "string_repeat"; "string_pad_end"; "string_replace_all"; "string_split" |]

let count = Array.length names

(* The string method each key lowers to, the one home of which methods
   this group answers; None for any other key. *)
let routine_of_key = function
  | "trim" -> Some trim_routine
  | "toUpperCase" | "toLowerCase" -> Some cased_routine
  | "repeat" -> Some repeat_routine
  | "padEnd" -> Some pad_end_routine
  | "replaceAll" -> Some replace_all_routine
  | "split" -> Some split_routine
  | _ -> None

(* The kind of each argument a method takes, in order, beside the routine
   it lowers to: the one home of each method's arity and argument kinds,
   which Lower_refusals checks and Lower lowers by. A Number argument is a
   number or an integer, handed to the routine as an f64 (the routine stops
   on one the VM stops on); a Text argument is a string. *)
type argument = Text_argument | Number_argument

(* The methods arguments_of_key knows, the one list of them. *)
let keys = [ "trim"; "toUpperCase"; "toLowerCase"; "repeat"; "padEnd"; "replaceAll"; "split" ]

let arguments_of_key = function
  | "trim" | "toUpperCase" | "toLowerCase" -> Some []
  | "repeat" -> Some [ Number_argument ]
  | "padEnd" -> Some [ Number_argument; Text_argument ]
  | "replaceAll" -> Some [ Text_argument; Text_argument ]
  | "split" -> Some [ Text_argument ]
  | _ -> None

(* The methods whose answer can pass node's longest string, so the routine
   takes too_long_text too. *)
let is_bounded key : bool = key = "repeat" || key = "replaceAll"

(* The stop each method can make, at a call on [line]: the VM's own text
   and line note (vm/string_rules.ml, Value_rules.line_note), so a module
   stops exactly where and as the VM does; None for a method that never
   stops. *)
let stop_text key ~line =
  let noted text = Some (Printf.sprintf "%s (line %d)" text line) in
  match key with
  | "toUpperCase" | "toLowerCase" -> noted (Printf.sprintf "unsupported: `%s` on a string with non-ASCII text" key)
  | "repeat" -> noted "unsupported: `repeat` of anything but a whole number of times"
  | "padEnd" -> noted "unsupported: `padStart` or `padEnd` other than to a whole length with ASCII text"
  | "replaceAll" -> noted "unsupported: `replaceAll` but of a string by a string without `$`, or `replaceAll` of the empty string"
  | "split" -> noted "unsupported: `split` into characters of a string with a character past U+FFFF"
  | _ -> None

(* repeat's and replaceAll's second stop, an answer past node's longest
   string: node's RangeError, with the line. *)
let too_long_text ~line = Printf.sprintf "RangeError: Invalid string length (line %d)" line

(* The VM's cap on repeat's count and padEnd's length (vm/string_rules.ml). *)
let most_times = 100_000_000L

(* node's longest string, in UTF-16 units (V8's String::kMaxLength on a
   64-bit build, 2^29 - 24): a repeat past it is JavaScript's RangeError. *)
let longest_string = 536_870_888L

let load_word = Strings_runtime.load_word
let load_units = Strings_runtime.load_units
let store_length = Strings_runtime.store_length
let store_units = Strings_runtime.store_units
let text_start = Strings_runtime.text_start

(* The byte [ahead] bytes past byte [place] of the text at [text]. *)
let byte_at ~text ~place ~ahead =
  [ local_get text; local_get place; num I32_add;
    load Memory_access.I32_load8_u ~align:0 ~offset:(String_layout.text_offset + ahead) ]

(* The byte [b] stored at byte [place] of the text at [made]. *)
let byte_stored ~made ~place ~b =
  [ local_get made; local_get place; num I32_add; local_get b;
    store Memory_access.I32_store8 ~align:0 ~offset:String_layout.text_offset ]

(* The address of byte [place] of the text at [text]. *)
let text_address ~text ~place = [ local_get text; text_start; num I32_add; local_get place; num I32_add ]

(* The stop: the trap routine writes the text at [why] ([why_length] bytes)
   and exits 1; it doesn't return. *)
let stopped ~trap ~why ~why_length =
  [ local_get why; local_get why_length; f64_const 0.0; i32_const 0; i32_const 0; i32_const 0; call trap;
    Wasm_instr.Unreachable ]

(* A new string of the i32 count of bytes in [count], its address in
   [made], its counts of bytes and of units written (the units the i64 the
   instructions [units] push). *)
let string_made ~allocate ~count ~made ~units =
  instructions [
    Strings_runtime.block_size_instructions [ local_get count ];
    [ call allocate; local_tee made; local_get count; num I64_extend_i32_u; store_length; local_get made ];
    units;
    [ store_units ];
  ]

(* 1 when [text]'s count of bytes is its count of units: ASCII text, since
   every other character has more bytes than units. *)
let ascii ~text = [ local_get text; load_word; local_get text; load_units; num I32_wrap_i64; num I32_eq ]

let is local value = [ local_get local; i32_const value; num I32_eq ]

(* The width in bytes of JavaScript's white space or line terminator that
   starts at byte [place] of [text], into [w]; 0 when none does, or when it
   would pass byte [limit]. The VM's set (String_to_number.space_width):
   ASCII 9 to 13 and 32, U+00A0, U+1680, U+2000 to U+200A, U+2028, U+2029,
   U+202F, U+205F, U+3000 and U+FEFF, each one UTF-16 unit. *)
let space_width ~text ~place ~limit ~w ~b0 ~b1 ~b2 =
  let fits n = [ local_get place; i32_const n; num I32_add; local_get limit; num I32_le_u ] in
  (* The parts' 0-or-1s combined by [op], each part after the first followed by it. *)
  let combined op parts = instructions (List.hd parts :: List.rev (List.rev_map (fun p -> instructions [ p; [ num op ] ]) (List.tl parts))) in
  let all = combined I32_and and any = combined I32_or in
  instructions [
    [ i32_const 0; local_set w ];
    byte_at ~text ~place ~ahead:0;
    [ local_tee b0; i32_const 0x20; num I32_eq; local_get b0; i32_const 9; num I32_sub; i32_const 5; num I32_lt_u;
      num I32_or; if_; i32_const 1; local_set w; Wasm_instr.Else ];
    is b0 0xC2; fits 2; [ num I32_and; if_ ];
    byte_at ~text ~place ~ahead:1;
    [ i32_const 0xA0; num I32_eq; i32_const 1; num I32_shl; local_set w; Wasm_instr.Else ];
    [ local_get b0; i32_const 0xE1; num I32_sub; i32_const (0xEF - 0xE1 + 1); num I32_lt_u ];
    fits 3;
    [ num I32_and; if_ ];
    byte_at ~text ~place ~ahead:1;
    [ local_set b1 ];
    byte_at ~text ~place ~ahead:2;
    [ local_set b2 ];
    any [
      all [ is b0 0xE1; is b1 0x9A; is b2 0x80 ];
      all [ is b0 0xE2; is b1 0x80;
            any [ [ local_get b2; i32_const 0x80; num I32_sub; i32_const 11; num I32_lt_u ]; is b2 0xA8; is b2 0xA9; is b2 0xAF ] ];
      all [ is b0 0xE2; is b1 0x81; is b2 0x9F ];
      all [ is b0 0xE3; is b1 0x80; is b2 0x80 ];
      all [ is b0 0xEF; is b1 0xBB; is b2 0xBF ];
    ];
    [ i32_const 3; num I32_mul; local_set w; Wasm_instr.End; Wasm_instr.End; Wasm_instr.End ];
  ]

(* trim(s): s's white space taken off both ends, into a new string; each
   character cut is one unit. *)
let trim_instructions allocate =
  let text = 1 and size = 2 and start = 3 and stop = 4 and w = 5 and b0 = 6 and b1 = 7 and b2 = 8 in
  let place = 9 and made = 10 and count = 11 and cut = 12 in
  let width ~limit = space_width ~text ~place ~limit ~w ~b0 ~b1 ~b2 in
  (* A cut of k bytes off the end, tried when k fit past start; a match
     goes back to the loop (depth 2 from inside both ifs). *)
  let ending k =
    instructions [
      [ local_get stop; local_get start; num I32_sub; i32_const k; num I32_ge_u; if_;
        local_get stop; i32_const k; num I32_sub; local_set place ];
      width ~limit:stop;
      [ local_get w; i32_const k; num I32_eq; if_; local_get stop; i32_const k; num I32_sub; local_set stop;
        local_get cut; i32_const 1; num I32_add; local_set cut; Wasm_instr.Br 2; Wasm_instr.End; Wasm_instr.End ];
    ]
  in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_tee text; load_word; local_set size ];
    [ block; loop; local_get start; local_get size; num I32_ge_u; Wasm_instr.Br_if 1; local_get start; local_set place ];
    width ~limit:size;
    [ local_get w; num I32_eqz; Wasm_instr.Br_if 1; local_get start; local_get w; num I32_add; local_set start;
      local_get cut; i32_const 1; num I32_add; local_set cut; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    [ local_get size; local_set stop; block; loop; local_get stop; local_get start; num I32_le_u; Wasm_instr.Br_if 1 ];
    ending 1; ending 2; ending 3;
    [ Wasm_instr.Br 1; Wasm_instr.End; Wasm_instr.End ];
    [ local_get stop; local_get start; num I32_sub; local_set count ];
    string_made ~allocate ~count ~made
      ~units:[ local_get text; load_units; local_get cut; num I64_extend_i32_u; num I64_sub ];
    [ local_get made; text_start; num I32_add ];
    text_address ~text ~place:start;
    [ local_get count; Wasm_instr.Memory_copy ];
    Strings_runtime.boxed_instructions made;
  ]

(* cased(s, upper, why, length): s's ASCII letters to upper case (upper 1)
   or lower (0), into a new string; text that isn't ASCII stops. *)
let cased_instructions ~allocate ~trap =
  let upper = 1 and why = 2 and why_length = 3 and text = 4 and size = 5 and made = 6 and place = 7 and b = 8 in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_tee text; load_word; local_set size ];
    ascii ~text;
    [ num I32_eqz; if_ ];
    stopped ~trap ~why ~why_length;
    [ Wasm_instr.End ];
    string_made ~allocate ~count:size ~made ~units:[ local_get size; num I64_extend_i32_u ];
    [ block; loop; local_get place; local_get size; num I32_ge_u; Wasm_instr.Br_if 1 ];
    byte_at ~text ~place ~ahead:0;
    (* A letter of the case asked against is its bit 0x20 flipped. *)
    [ local_set b; local_get b; i32_const 0x20; num I32_xor; local_get b; local_get b; i32_const 0x61; i32_const 0x41;
      local_get upper; Wasm_instr.Select; num I32_sub; i32_const 26; num I32_lt_u; Wasm_instr.Select; local_set b ];
    byte_stored ~made ~place ~b;
    [ local_get place; i32_const 1; num I32_add; local_set place; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    Strings_runtime.boxed_instructions made;
  ]

(* 1 when the f64 in [given] is whole and below the VM's cap (NaN is
   neither). *)
let whole_below_cap given =
  [ local_get given; num F64_trunc; local_get given; num F64_eq; local_get given; f64_const (Int64.to_float most_times);
    num F64_lt; num I32_and ]

(* repeat(s, n, why, length, long, long_length): n copies of s, into a new
   string; n not a whole number from 0 to below the VM's cap (NaN, a
   fraction, a negative: JavaScript's RangeError or ToIntegerOrInfinity's
   truncation, which the VM refuses alike) stops with why, and an answer
   past node's longest string with long (JavaScript's RangeError). *)
let repeat_instructions ~allocate ~trap =
  let given = 1 and why = 2 and why_length = 3 and long = 4 and long_length = 5 in
  let text = 6 and size = 7 and total = 8 and made = 9 and place = 10 and times = 11 in
  instructions [
    whole_below_cap given;
    [ local_get given; f64_const 0.0; num F64_ge; num I32_and; num I32_eqz; if_ ];
    stopped ~trap ~why ~why_length;
    [ Wasm_instr.End; local_get given; num I64_trunc_f64_s; local_set times ];
    [ local_get 0; num I32_wrap_i64; local_tee text; load_units; local_get times; num I64_mul;
      i64_const longest_string; num I64_gt_s; if_ ];
    stopped ~trap ~why:long ~why_length:long_length;
    [ Wasm_instr.End ];
    [ local_get text; load_word; local_tee size; num I64_extend_i32_u; local_get times; num I64_mul; num I32_wrap_i64;
      local_set total ];
    string_made ~allocate ~count:total ~made ~units:[ local_get text; load_units; local_get times; num I64_mul ];
    [ block; loop; local_get place; local_get total; num I32_ge_u; Wasm_instr.Br_if 1 ];
    text_address ~text:made ~place;
    [ local_get text; text_start; num I32_add; local_get size; Wasm_instr.Memory_copy;
      local_get place; local_get size; num I32_add; local_set place; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    Strings_runtime.boxed_instructions made;
  ]

(* pad_end(s, n, fill, why, length): s, then fill repeated and its last copy
   cut, to n bytes, into a new string; s unchanged (a copy) when n is at
   most its length or fill is empty. As the VM: s and fill ASCII (so a byte
   is a unit and no cut splits a character) and n whole and below its cap,
   else the stop. *)
let pad_end_instructions ~allocate ~trap =
  let given = 1 and why = 3 and why_length = 4 and text = 5 and size = 6 and fill = 7 and fill_size = 8 in
  let made = 9 and place = 10 and total = 11 and chunk = 12 and target = 13 in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_tee text; load_word; local_set size;
      local_get 2; num I32_wrap_i64; local_tee fill; load_word; local_set fill_size ];
    ascii ~text;
    ascii ~text:fill;
    [ num I32_and ];
    whole_below_cap given;
    [ num I32_and; num I32_eqz; if_ ];
    stopped ~trap ~why ~why_length;
    [ Wasm_instr.End ];
    (* A negative length is 0, as the VM takes it. *)
    [ local_get given; f64_const 0.0; num F64_max; num I64_trunc_f64_s; local_set target ];
    (* The length: n when it passes s's and fill has bytes, else s's. *)
    [ local_get target; num I32_wrap_i64; local_get size; local_get target; local_get size; num I64_extend_i32_u;
      num I64_gt_s; local_get fill_size; i32_const 0; num I32_ne; num I32_and; Wasm_instr.Select; local_set total ];
    string_made ~allocate ~count:total ~made ~units:[ local_get total; num I64_extend_i32_u ];
    [ local_get made; text_start; num I32_add; local_get text; text_start; num I32_add; local_get size;
      Wasm_instr.Memory_copy; local_get size; local_set place ];
    [ block; loop; local_get place; local_get total; num I32_ge_u; Wasm_instr.Br_if 1;
      local_get total; local_get place; num I32_sub; local_tee chunk; local_get fill_size; local_get chunk;
      local_get fill_size; num I32_lt_u; Wasm_instr.Select; local_set chunk ];
    text_address ~text:made ~place;
    [ local_get fill; text_start; num I32_add; local_get chunk; Wasm_instr.Memory_copy;
      local_get place; local_get chunk; num I32_add; local_set place; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    Strings_runtime.boxed_instructions made;
  ]

(* Into [found], 1 when [sought]'s [count] bytes are [text]'s from byte
   [place] (the caller has checked they fit); [offset] the walk's. A
   UTF-8 match of whole characters starts and ends on character
   boundaries (a lead byte is never a continuation byte), so it is
   exactly a match of UTF-16 units. *)
let matched_at ~text ~place ~sought ~count ~offset ~found =
  instructions [
    [ i32_const 1; local_set found; i32_const 0; local_set offset; block; loop; local_get offset; local_get count;
      num I32_ge_u; Wasm_instr.Br_if 1; local_get text; local_get place; num I32_add; local_get offset; num I32_add;
      Strings_runtime.load_text_byte; local_get sought; local_get offset; num I32_add; Strings_runtime.load_text_byte;
      num I32_ne; if_; i32_const 0; local_set found; Wasm_instr.Br 2; Wasm_instr.End;
      local_get offset; i32_const 1; num I32_add; local_set offset; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
  ]

(* replace_all(s, p, r, why, length, long, long_length): every match of p
   in s, left to right and not overlapping, replaced by r, into a new
   string; p empty, or r holding a '$' (JavaScript's replacement patterns),
   is the VM's stop. Two walks: the matches counted, then the bytes
   written; between them, an answer past node's longest string (its units
   worked out in 64 bits) stops with long (JavaScript's RangeError), as
   repeat's does. *)
let replace_all_instructions ~allocate ~trap =
  let why = 3 and why_length = 4 and long = 5 and long_length = 6 and text = 7 and size = 8 and sought = 9 in
  let sought_size = 10 and with_ = 11 and with_size = 12 and place = 13 and matches = 14 and offset = 15 in
  let found = 16 and made = 17 and out = 18 and total = 19 and b = 20 in
  let units =
    [ local_get text; load_units; local_get matches; num I64_extend_i32_u; local_get with_; load_units;
      local_get sought; load_units; num I64_sub; num I64_mul; num I64_add ]
  in
  let matched = matched_at ~text ~place ~sought ~count:sought_size ~offset ~found in
  (* While a whole match still fits at place: the loop's test. *)
  let fits = [ local_get place; local_get sought_size; num I32_add; local_get size; num I32_le_u ] in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_tee text; load_word; local_set size;
      local_get 1; num I32_wrap_i64; local_tee sought; load_word; local_set sought_size;
      local_get 2; num I32_wrap_i64; local_tee with_; load_word; local_set with_size ];
    (* found: 1 when r holds a '$'. *)
    [ block; loop; local_get place; local_get with_size; num I32_ge_u; Wasm_instr.Br_if 1 ];
    byte_at ~text:with_ ~place ~ahead:0;
    [ i32_const 0x24; num I32_eq; local_get found; num I32_or; local_set found;
      local_get place; i32_const 1; num I32_add; local_set place; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    [ local_get found; local_get sought_size; num I32_eqz; num I32_or; if_ ];
    stopped ~trap ~why ~why_length;
    [ Wasm_instr.End; i32_const 0; local_set place ];
    [ block; loop ];
    fits;
    [ num I32_eqz; Wasm_instr.Br_if 1 ];
    matched;
    [ local_get matches; local_get found; num I32_add; local_set matches;
      local_get place; local_get sought_size; i32_const 1; local_get found; Wasm_instr.Select; num I32_add; local_set place;
      Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    units;
    [ i64_const longest_string; num I64_gt_s; if_ ];
    stopped ~trap ~why:long ~why_length:long_length;
    (* Under the longest string, the bytes (at most 3 a unit) fit an i32. *)
    [ Wasm_instr.End; local_get size; num I64_extend_i32_u; local_get matches; num I64_extend_i32_u; local_get with_size;
      num I64_extend_i32_u; local_get sought_size; num I64_extend_i32_u; num I64_sub; num I64_mul; num I64_add;
      num I32_wrap_i64; local_set total ];
    string_made ~allocate ~count:total ~made ~units;
    [ i32_const 0; local_set place; block; loop; local_get place; local_get size; num I32_ge_u; Wasm_instr.Br_if 1;
      i32_const 0; local_set found ];
    fits;
    [ if_ ];
    matched;
    [ Wasm_instr.End; local_get found; if_ ];
    text_address ~text:made ~place:out;
    [ local_get with_; text_start; num I32_add; local_get with_size; Wasm_instr.Memory_copy;
      local_get out; local_get with_size; num I32_add; local_set out;
      local_get place; local_get sought_size; num I32_add; local_set place; Wasm_instr.Else ];
    byte_at ~text ~place ~ahead:0;
    [ local_set b ];
    byte_stored ~made ~place:out ~b;
    [ local_get out; i32_const 1; num I32_add; local_set out; local_get place; i32_const 1; num I32_add; local_set place;
      Wasm_instr.End; Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End ];
    Strings_runtime.boxed_instructions made;
  ]

(* split(s, sep, why, length): s's pieces between the matches of sep, left
   to right, every empty piece kept, into a new array of new strings
   (Arrays' new and value_push); an empty sep gives each character, and a
   character past U+FFFF there is the VM's stop (JavaScript would split
   its pair into two halves). An empty s split by an empty sep is []. *)
let split_instructions ~allocate ~trap ~new_array ~value_push =
  let why = 2 and why_length = 3 and text = 4 and size = 5 and sought = 6 and sought_size = 7 in
  let place = 8 and from = 9 and offset = 10 and found = 11 and made = 12 and count = 13 and units = 14 and b = 15 in
  let lead = 16 and array = 17 in
  (* The piece of s's bytes from [from] to [to_] made a string and pushed;
     its units counted (a byte a unit in ASCII text, else each byte but a
     continuation one, and one more for a 4-byte lead). *)
  let pushed ~to_ =
    instructions [
      [ local_get to_; local_get from; num I32_sub; local_set count ];
      [ local_get count; local_set units ];
      ascii ~text;
      [ num I32_eqz; if_; i32_const 0; local_set units; local_get from; local_set offset; block; loop;
        local_get offset; local_get to_; num I32_ge_u; Wasm_instr.Br_if 1 ];
      byte_at ~text ~place:offset ~ahead:0;
      [ local_tee b; i32_const String_layout.continuation_mask; num I32_and; i32_const String_layout.continuation_low;
        num I32_ne; local_get units; num I32_add; local_get b; i32_const String_layout.lead_four_bytes; num I32_ge_u;
        num I32_add; local_set units; local_get offset; i32_const 1; num I32_add; local_set offset; Wasm_instr.Br 0;
        Wasm_instr.End; Wasm_instr.End; Wasm_instr.End ];
      string_made ~allocate ~count ~made ~units:[ local_get units; num I64_extend_i32_u ];
      [ local_get made; text_start; num I32_add ];
      text_address ~text ~place:from;
      [ local_get count; Wasm_instr.Memory_copy; local_get array ];
      Strings_runtime.boxed_instructions made;
      [ call value_push; Wasm_instr.Drop ];
    ]
  in
  instructions [
    [ local_get 0; num I32_wrap_i64; local_tee text; load_word; local_set size;
      local_get 1; num I32_wrap_i64; local_tee sought; load_word; local_set sought_size ];
    [ i32_const 0; i32_const Arrays_runtime.value_shift; i32_const Arrays_runtime.values_code; call new_array;
      local_set array ];
    [ local_get sought_size; num I32_eqz; if_ ];
    (* Each character: a 4-byte lead anywhere stops first. *)
    [ block; loop; local_get place; local_get size; num I32_ge_u; Wasm_instr.Br_if 1 ];
    byte_at ~text ~place ~ahead:0;
    [ i32_const String_layout.lead_four_bytes; num I32_ge_u; if_ ];
    stopped ~trap ~why ~why_length;
    [ Wasm_instr.End; local_get place; i32_const 1; num I32_add; local_set place; Wasm_instr.Br 0; Wasm_instr.End;
      Wasm_instr.End ];
    [ i32_const 0; local_set place; block; loop; local_get place; local_get size; num I32_ge_u; Wasm_instr.Br_if 1;
      local_get place; local_set from ];
    byte_at ~text ~place ~ahead:0;
    [ local_tee lead; i32_const String_layout.lead_two_bytes; num I32_ge_u; i32_const 1; num I32_add; local_get lead;
      i32_const String_layout.lead_three_bytes; num I32_ge_u; num I32_add; local_get place; num I32_add; local_set place ];
    pushed ~to_:place;
    [ Wasm_instr.Br 0; Wasm_instr.End; Wasm_instr.End; local_get array; Wasm_instr.Return; Wasm_instr.End ];
    (* By a separator. *)
    [ block; loop; local_get place; local_get sought_size; num I32_add; local_get size; num I32_gt_u; Wasm_instr.Br_if 1 ];
    matched_at ~text ~place ~sought ~count:sought_size ~offset ~found;
    [ local_get found; if_ ];
    pushed ~to_:place;
    [ local_get place; local_get sought_size; num I32_add; local_tee place; local_set from; Wasm_instr.Else;
      local_get place; i32_const 1; num I32_add; local_set place; Wasm_instr.End; Wasm_instr.Br 0; Wasm_instr.End;
      Wasm_instr.End ];
    pushed ~to_:size;
    [ local_get array ];
  ]

(* The group, in its order, given allocate's, the trap routine's and
   Arrays' new and value_push's function indexes. *)
let routines ~allocate ~trap ~new_array ~value_push : Runtime_routine.t array =
  let i32s n = List.init n (fun _ -> Value_type.I32) in
  (* [n] i32 locals, then one i64. *)
  let i32s_then_i64 n = List.init (n + 1) (fun i -> if i < n then Value_type.I32 else Value_type.I64) in
  let routine parameters results locals body : Runtime_routine.t = { signature = { parameters; results }; locals; body } in
  [|
    routine [ I64 ] [ I64 ] (i32s 12) (trim_instructions allocate);
    routine [ I64; I32; I32; I32 ] [ I64 ] (i32s 5) (cased_instructions ~allocate ~trap);
    routine [ I64; F64; I32; I32; I32; I32 ] [ I64 ] (i32s_then_i64 5) (repeat_instructions ~allocate ~trap);
    routine [ I64; F64; I64; I32; I32 ] [ I64 ] (i32s_then_i64 8) (pad_end_instructions ~allocate ~trap);
    routine [ I64; I64; I64; I32; I32; I32; I32 ] [ I64 ] (i32s 14) (replace_all_instructions ~allocate ~trap);
    routine [ I64; I64; I32; I32 ] [ I64 ] (i32s_then_i64 13) (split_instructions ~allocate ~trap ~new_array ~value_push);
  |]
