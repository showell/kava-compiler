(* The VM's string value (docs/VM.md). A text is a run of bytes, valid
   UTF-8, with its byte length and whether every byte is ASCII kept beside
   it, both found once, when the value is made.

   A text made from an OCaml string is that string itself (a [Literal]); a
   text made by appending lives in a [store], a byte array that several
   values can share, each one a prefix of it with a length of its own. The
   rules that keep every value reading its own text:

   1. A byte of a store, once written, is never written again: writes go
      only to [used, used + |piece|), and [used] only grows.
   2. Every value on a store is a prefix of it: [length <= used], and
      [bytes[0, length)] is the value's text for as long as it lives.
   3. No raw bytes leave the module: [to_string] copies a stored text, so no
      OCaml string ever shares a store's bytes.
   4. A fresh store is made exactly full. A store grows only when its newest
      value (the one whose length is [used]) is appended to; the grown
      bytes go to a new store record, holding the newest value alone, so an
      older value never keeps the larger array alive: a value pins at most
      about twice its own length.
   5. An append of [""], or onto [""], gives the other value itself, so no
      two values on one store have the same length.

   So an append to the newest value writes in place, and one to any other
   value copies: a loop [s += x] costs O(the text) in all, and a branch off
   an older value costs one copy, never a wrong answer. The VM runs on one
   thread, so nothing appends between the newest test and the write.

   Beside each text is its length in UTF-16 code units, JavaScript's
   `length`, found in the scan that finds is_ascii: one unit for each
   character, two for one past U+FFFF (a 4-byte sequence). It is kept, so a
   loop that reads `s.length` costs no scan a turn; an append adds the two
   lengths.

   And a non-ASCII text read by position has a UTF-16 index ([unit_index]):
   for each code unit, the byte where its character starts, the two units
   of a character past U+FFFF sharing one. It is built lazily, from the
   last byte indexed up to the length asked for. A store keeps one index
   for every value on it: by rules 1 and 2 each value's units are a prefix
   of the store's, so a loop that appends and then reads by position
   indexes only the new bytes, O(the text) in all. A store grown to new
   bytes starts a new index, built again once a doubling. A literal's
   value keeps an index of its own; an ASCII text never builds one, its
   units being its bytes. *)

(* The starts, 4 bytes each (a text is under 2^31 bytes), [units] of them
   filled, covering the bytes before [indexed]. *)
type unit_index = { mutable starts : Bytes.t; mutable units : int; mutable indexed : int }

let new_index () : unit_index = { starts = Bytes.empty; units = 0; indexed = 0 }

type store = { bytes : Bytes.t; mutable used : int; index : unit_index }

type body = Literal of string | Stored of store

(* [no_comparison] is a function, first, so polymorphic [=] and [<>] raise
   Invalid_argument instead of comparing a store's spare bytes (the .mli
   says what it does not catch). *)
(* [index] is the store's for a stored text, the value's own for a
   literal. *)
type t = { no_comparison : unit -> unit; body : body; length : int; is_ascii : bool; utf16_length : int; index : unit_index }
[@@warning "-69"]

let no_comparison () = ()

(* One scan of valid UTF-8 [s]: whether every byte is ASCII, and its
   UTF-16 length: its bytes, less each continuation byte (10xxxxxx), plus
   one for each 4-byte lead (11110xxx), whose character is two units. *)
let of_string (s : string) : t =
  let units = ref (String.length s) and is_ascii = ref true in
  for i = 0 to String.length s - 1 do
    let byte = Char.code (String.unsafe_get s i) in
    if byte >= 0x80 then begin
      is_ascii := false;
      if byte land 0xC0 = 0x80 then decr units else if byte >= 0xF0 then incr units
    end
  done;
  { no_comparison; body = Literal s; length = String.length s; is_ascii = !is_ascii; utf16_length = !units; index = new_index () }

let empty : t = of_string ""

(* The 128 one-byte ASCII texts, made once and shared: values are
   immutable, and a Literal is never written. *)
let ascii_texts : t array = Array.init 128 (fun byte -> of_string (String.make 1 (Char.chr byte)))

let of_ascii_byte (byte : int) : t =
  if byte < 0 || byte >= 128 then invalid_arg "Text_value.of_ascii_byte: not an ASCII byte" else ascii_texts.(byte)

let to_string (t : t) : string =
  match t.body with
  | Literal s -> s
  | Stored st -> Bytes.sub_string st.bytes 0 t.length

let length_in_bytes (t : t) : int = t.length

let is_ascii (t : t) : bool = t.is_ascii

let length_in_utf16_units (t : t) : int = t.utf16_length

let is_empty (t : t) : bool = t.length = 0

(* The byte at [byte_index], unchecked: callers keep it in [0, length). *)
let unsafe_byte (t : t) (byte_index : int) : int =
  match t.body with
  | Literal s -> Char.code (String.unsafe_get s byte_index)
  | Stored st -> Char.code (Bytes.unsafe_get st.bytes byte_index)

let byte_at (t : t) (byte_index : int) : int =
  if byte_index < 0 || byte_index >= t.length then invalid_arg "Text_value.byte_at: outside the text"
  else unsafe_byte t byte_index

(* Copies [t]'s bytes into [destination] at [at]. *)
let blit_into (t : t) (destination : Bytes.t) (at : int) : unit =
  match t.body with
  | Literal s -> Bytes.blit_string s 0 destination at t.length
  | Stored st -> Bytes.blit st.bytes 0 destination at t.length

let appended (t : t) (piece : t) : t =
  if piece.length = 0 then t
  else if t.length = 0 then piece
  else
    let total = t.length + piece.length in
    let is_ascii = t.is_ascii && piece.is_ascii in
    let utf16_length = t.utf16_length + piece.utf16_length in
    match t.body with
    | Stored st when st.used = t.length && total <= Bytes.length st.bytes ->
      blit_into piece st.bytes t.length;
      st.used <- total;
      { no_comparison; body = Stored st; length = total; is_ascii; utf16_length; index = st.index }
    | Stored st when st.used = t.length ->
      let grown = Bytes.create (max total (2 * Bytes.length st.bytes)) in
      Bytes.blit st.bytes 0 grown 0 t.length;
      blit_into piece grown t.length;
      let st' = { bytes = grown; used = total; index = new_index () } in
      { no_comparison; body = Stored st'; length = total; is_ascii; utf16_length; index = st'.index }
    | _ ->
      let bytes = Bytes.create total in
      blit_into t bytes 0;
      blit_into piece bytes t.length;
      let st' = { bytes; used = total; index = new_index () } in
      { no_comparison; body = Stored st'; length = total; is_ascii; utf16_length; index = st'.index }

(* Whether [a] and [b] hold the same bytes on [0, length) from [a_start]
   and [b_start]. *)
let same_bytes (a : t) (a_start : int) (b : t) (b_start : int) (length : int) : bool =
  let rec from k = k >= length || (unsafe_byte a (a_start + k) = unsafe_byte b (b_start + k) && from (k + 1)) in
  from 0

let is_same_store (a : t) (b : t) : bool =
  match (a.body, b.body) with
  | Literal x, Literal y -> x == y
  | Stored x, Stored y -> x == y
  | _ -> false

let equal (a : t) (b : t) : bool =
  a.length = b.length && (is_same_store a b || same_bytes a 0 b 0 a.length)

let compare_bytes (a : t) (b : t) : int =
  let common = min a.length b.length in
  let rec from k =
    if k >= common then compare a.length b.length
    else
      let x = unsafe_byte a k and y = unsafe_byte b k in
      if x <> y then compare x y else from (k + 1)
  in
  if is_same_store a b then compare a.length b.length else from 0

let is_continuation_byte (byte : int) : bool = byte land 0xC0 = 0x80

(* Whether a cut at [byte_index] falls inside a character. *)
let cuts_a_character (t : t) (byte_index : int) : bool =
  (not t.is_ascii) && byte_index < t.length && is_continuation_byte (unsafe_byte t byte_index)

let sub (t : t) ~(start_byte : int) ~(length_in_bytes : int) : t =
  if start_byte < 0 || length_in_bytes < 0 || start_byte + length_in_bytes > t.length then
    invalid_arg "Text_value.sub: outside the text"
  else if cuts_a_character t start_byte || cuts_a_character t (start_byte + length_in_bytes) then
    invalid_arg "Text_value.sub: a cut inside a character"
  else if length_in_bytes = t.length then t
  else if length_in_bytes = 1 && t.is_ascii then ascii_texts.(unsafe_byte t start_byte)
  else
    let s =
      match t.body with
      | Literal s -> String.sub s start_byte length_in_bytes
      | Stored st -> Bytes.sub_string st.bytes start_byte length_in_bytes
    in
    if t.is_ascii then { no_comparison; body = Literal s; length = length_in_bytes; is_ascii = true; utf16_length = length_in_bytes; index = new_index () } else of_string s

let byte_index_from (t : t) ~(phrase : t) ~(from_byte : int) : int option =
  let last_start = t.length - phrase.length in
  let rec from i =
    if i > last_start then None else if same_bytes t i phrase 0 phrase.length then Some i else from (i + 1)
  in
  from (max 0 from_byte)

let last_byte_index (t : t) ~(phrase : t) : int option =
  let rec from i = if i < 0 then None else if same_bytes t i phrase 0 phrase.length then Some i else from (i - 1) in
  from (t.length - phrase.length)

let starts_with (t : t) ~(prefix : t) : bool =
  prefix.length <= t.length && same_bytes t 0 prefix 0 prefix.length

let ends_with (t : t) ~(suffix : t) : bool =
  suffix.length <= t.length && same_bytes t (t.length - suffix.length) suffix 0 suffix.length

(* A character's width in bytes, from its UTF-8 lead byte. *)
let width_of_lead (lead : int) : int =
  if lead >= 0xF0 then 4 else if lead >= 0xE0 then 3 else if lead >= 0xC0 then 2 else 1

let characters (t : t) : t Roc.Rlist.t =
  let rec from i so_far =
    if i >= t.length then List.rev so_far
    else
      let width = width_of_lead (unsafe_byte t i) in
      from (i + width) (sub t ~start_byte:i ~length_in_bytes:width :: so_far)
  in
  Roc.Rlist.of_list (from 0 [])

let int32_holds (n : int) : bool = Int32.to_int (Int32.of_int n) = n

(* A start pushed onto the index, its bytes grown by doubling. *)
let pushed_start (index : unit_index) (byte_index : int) : unit =
  if not (int32_holds byte_index) then invalid_arg "Text_value: a text past 2^31 bytes has no 4-byte unit index";
  if 4 * (index.units + 1) > Bytes.length index.starts then begin
    let grown = Bytes.create (max 64 (2 * Bytes.length index.starts)) in
    Bytes.blit index.starts 0 grown 0 (4 * index.units);
    index.starts <- grown
  end;
  Bytes.set_int32_le index.starts (4 * index.units) (Int32.of_int byte_index);
  index.units <- index.units + 1

(* [t]'s index, extended to cover its bytes: the bytes indexed before are
   never indexed again (the type's rules). *)
let indexed (t : t) : unit_index =
  let index = t.index in
  while index.indexed < t.length do
    let at = index.indexed in
    let width = width_of_lead (unsafe_byte t at) in
    pushed_start index at;
    if width = 4 then pushed_start index at;
    index.indexed <- at + width
  done;
  index

(* The byte where unit [unit] of [t]'s characters starts, [t]'s length for
   [unit] = its units; [index] covers [t]. *)
let start_of (t : t) (index : unit_index) (unit : int) : int =
  if unit >= t.utf16_length then t.length else Int32.to_int (Bytes.get_int32_le index.starts (4 * unit))

(* Whether unit [unit] is the second half of a character past U+FFFF. *)
let is_low_half (t : t) (index : unit_index) (unit : int) : bool = unit > 0 && start_of t index (unit - 1) = start_of t index unit

let code_unit_at (t : t) (unit : int) : int =
  if unit < 0 || unit >= t.utf16_length then invalid_arg "Text_value.code_unit_at: outside the text"
  else if t.is_ascii then unsafe_byte t unit
  else
    let index = indexed t in
    let at = start_of t index unit in
    let lead = unsafe_byte t at in
    let next k = unsafe_byte t (at + k) land 0x3F in
    match width_of_lead lead with
    | 1 -> lead
    | 2 -> ((lead land 0x1F) lsl 6) lor next 1
    | 3 -> ((lead land 0x0F) lsl 12) lor (next 1 lsl 6) lor next 2
    | _ ->
      let above = (((lead land 0x07) lsl 18) lor (next 1 lsl 12) lor (next 2 lsl 6) lor next 3) - 0x10000 in
      if is_low_half t index unit then 0xDC00 lor (above land 0x3FF) else 0xD800 lor (above lsr 10)

let byte_of_unit (t : t) (unit : int) : int option =
  if unit < 0 || unit > t.utf16_length then invalid_arg "Text_value.byte_of_unit: outside the text"
  else if t.is_ascii then Some unit
  else
    let index = indexed t in
    if is_low_half t index unit then None else Some (start_of t index unit)

let byte_at_or_after_unit (t : t) (unit : int) : int =
  if unit < 0 || unit > t.utf16_length then invalid_arg "Text_value.byte_at_or_after_unit: outside the text"
  else if t.is_ascii then unit
  else
    let index = indexed t in
    if is_low_half t index unit then start_of t index (unit + 1) else start_of t index unit

let unit_of_byte (t : t) (byte_index : int) : int =
  if byte_index < 0 || byte_index > t.length then invalid_arg "Text_value.unit_of_byte: outside the text"
  else if t.is_ascii then byte_index
  else
    (* The first unit whose character starts at or after the byte: the
       starts never decrease, so a binary search. *)
    let index = indexed t in
    let low = ref 0 and high = ref t.utf16_length in
    while !low < !high do
      let middle = (!low + !high) / 2 in
      if start_of t index middle < byte_index then low := middle + 1 else high := middle
    done;
    !low

(* Each character is one unit but one past U+FFFF (a 4-byte lead), so the
   units outnumber the characters exactly when there is one. *)
let has_pairs (t : t) : bool =
  let characters = ref 0 in
  for i = 0 to t.length - 1 do
    if not (is_continuation_byte (unsafe_byte t i)) then incr characters
  done;
  !characters <> t.utf16_length
