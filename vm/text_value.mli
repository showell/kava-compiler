(* The VM's string value: a text of UTF-8 bytes, with its byte length and
   whether it is all ASCII found once, when it is made. Values are
   immutable. Appending to the newest value made on a text's bytes writes
   in place, so a loop of appends costs O(the text) in all; text_value.ml
   states the rules that keep every older value reading its own text.

   Positions and lengths are in bytes, but for [length_in_utf16_units] and
   the UTF-16 positions below, JavaScript's, which the VM's positional
   reads take on any text. For ASCII text a byte is a character and a
   UTF-16 code unit, so they cost nothing more; other text is read through
   a UTF-16 index kept on its bytes (text_value.ml).

   Compare texts with [equal] and [compare_bytes], never with OCaml's
   polymorphic comparisons: [=] and [<>] raise Invalid_argument, but
   [compare] (and so a Map, Set, Rdict or Rset ordered by it) passes over
   the guard when both sides share it, and would read a store's spare
   bytes, giving wrong answers without raising. *)

type t

val empty : t

(* The one-byte text of an ASCII byte (0 to 127), shared, so it allocates
   nothing; Invalid_argument for any other byte. *)
val of_ascii_byte : int -> t

(* The string itself, no copy: a text read from a literal, a key or a
   method's result. O(the string's length), its ASCII scan. *)
val of_string : string -> t

(* A string of the text's bytes: the string itself for a text made by
   [of_string], else a copy. *)
val to_string : t -> string

val length_in_bytes : t -> int
val is_ascii : t -> bool

(* JavaScript's `length`: the text's UTF-16 code units, one a character and
   two for a character past U+FFFF. Kept beside the text, found in the scan
   that makes it, so O(1). *)
val length_in_utf16_units : t -> int
val is_empty : t -> bool

(* The byte (0 to 255) at a byte index; Invalid_argument outside
   [0, length_in_bytes). *)
val byte_at : t -> int -> int

(* The first text's bytes, then the second's. Amortized O(the second's
   length) when the first is the newest value on its bytes, else a copy of
   both. *)
val appended : t -> t -> t

(* Whether the two hold the same bytes. *)
val equal : t -> t -> bool

(* Negative, zero or positive as the first's bytes order before, the same
   as, or after the second's: unsigned bytes, a proper prefix first
   (String.compare's order). *)
val compare_bytes : t -> t -> int

(* The [length_in_bytes] bytes from [start_byte]. Invalid_argument when
   they pass either end, or when either cut falls inside a character (on a
   UTF-8 continuation byte). *)
val sub : t -> start_byte:int -> length_in_bytes:int -> t

(* The first byte index at or after [from_byte] (taken as 0 when negative)
   where [phrase] occurs; an empty phrase occurs at every index up to the
   length (Rstr.find's answer). *)
val byte_index_from : t -> phrase:t -> from_byte:int -> int option

(* The last byte index where [phrase] occurs; an empty phrase's is the
   length. *)
val last_byte_index : t -> phrase:t -> int option

val starts_with : t -> prefix:t -> bool
val ends_with : t -> suffix:t -> bool

(* The text's characters, each its whole UTF-8 sequence (1 to 4 bytes), in
   order. *)
val characters : t -> t Roc.Rlist.t

(* UTF-16 positions, JavaScript's, on any text. A unit index runs from 0 to
   [length_in_utf16_units]. For ASCII text a unit is a byte and these are
   O(1) with nothing kept; for other text the first call builds the text's
   UTF-16 index (O(the text), one int a unit, kept beside it) and later
   calls are O(1) ([unit_of_byte] O(log n)). So a loop over a text's units
   costs O(the text) in all. *)

(* The UTF-16 code unit at a unit index: a character's code, or for a
   character past U+FFFF, its high or its low surrogate (0xD800 to 0xDFFF),
   as charCodeAt gives. Invalid_argument outside [0, units). *)
val code_unit_at : t -> int -> int

(* The byte where a cut at a unit index falls ([0, units], the end too), or
   None when it falls between the two halves of a character past U+FFFF. *)
val byte_of_unit : t -> int -> int option

(* The byte of the first character starting at or after a unit index:
   [byte_of_unit]'s, or past the character when the index is a low half. *)
val byte_at_or_after_unit : t -> int -> int

(* The unit index of a byte where a character starts (or the length). *)
val unit_of_byte : t -> int -> int

(* Whether the text holds a character past U+FFFF (two units). O(the text). *)
val has_pairs : t -> bool

(* Whether an int is a signed 32-bit int (-2^31 to 2^31 - 1), as each
   start in the UTF-16 index is kept: a text past 2^31 bytes has no index.
   Every int is one under js_of_ocaml (32 bits) and wasm_of_ocaml (31); it
   is found by a round trip through Int32, not by a constant 2^31 - 1,
   which wasm_of_ocaml's int would truncate to -1 (so every start would be
   refused; scripts/browser_targets.shale fails on such a constant). *)
val int32_holds : int -> bool
