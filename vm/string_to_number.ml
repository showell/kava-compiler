(* JavaScript's StringToNumber (string_to_number.mli). The text is UTF-8;
   the grammar is checked here, byte by byte, and only a text that passes
   it reaches float_of_string, which rounds to the nearest double (strtod's
   rounding) but also takes what JavaScript doesn't (`1_0`, `nan`, `0x1p3`). *)

(* The width in bytes of the white space or line terminator that starts at
   byte [i], or 0 when none does. *)
let is_ascii_space (byte : int) : bool = byte = 0x20 || (byte >= 0x09 && byte <= 0x0D)

let space_width (s : string) (i : int) : int =
  let n = String.length s in
  let byte k = if i + k < n then Char.code s.[i + k] else -1 in
  match byte 0 with
  | b when is_ascii_space b -> 1
  | 0xC2 when byte 1 = 0xA0 -> 2
  | 0xE1 when byte 1 = 0x9A && byte 2 = 0x80 -> 3
  | 0xE2 when byte 1 = 0x80 && ((byte 2 >= 0x80 && byte 2 <= 0x8A) || byte 2 = 0xA8 || byte 2 = 0xA9 || byte 2 = 0xAF) -> 3
  | 0xE2 when byte 1 = 0x81 && byte 2 = 0x9F -> 3
  | 0xE3 when byte 1 = 0x80 && byte 2 = 0x80 -> 3
  | 0xEF when byte 1 = 0xBB && byte 2 = 0xBF -> 3
  | _ -> 0

let trimmed_ends (s : string) ~(trim_start : bool) ~(trim_end : bool) : string =
  let start = ref 0 in
  let stepping = ref trim_start in
  while !stepping do
    let w = space_width s !start in
    if w = 0 then stepping := false else start := !start + w
  done;
  let stop = ref (String.length s) in
  stepping := trim_end;
  while !stepping do
    (* The white space ending at [stop], if any: each is 1 to 3 bytes. *)
    let ending w = !stop - w >= !start && space_width s (!stop - w) = w in
    if ending 1 then stop := !stop - 1
    else if ending 2 then stop := !stop - 2
    else if ending 3 then stop := !stop - 3
    else stepping := false
  done;
  String.sub s !start (!stop - !start)

let is_digit (c : char) : bool = c >= '0' && c <= '9'

(* Whether [s] from [from] is a run of at least one character [accepted]
   takes. *)
let all_from (accepted : char -> bool) (s : string) (from : int) : bool =
  let n = String.length s in
  let ok = ref (from < n) in
  for i = from to n - 1 do
    if not (accepted s.[i]) then ok := false
  done;
  !ok

(* Whether [s] is an unsigned decimal: digits, an optional fraction (at
   least one digit on one side of the point), an optional exponent. *)
let is_unsigned_decimal (s : string) : bool =
  let n = String.length s in
  let i = ref 0 in
  let digits () =
    let begun = !i in
    while !i < n && is_digit s.[!i] do incr i done;
    !i - begun
  in
  let whole = digits () in
  let fraction = if !i < n && s.[!i] = '.' then (incr i; digits ()) else 0 in
  if whole + fraction = 0 then false
  else if !i = n then true
  else if s.[!i] = 'e' || s.[!i] = 'E' then begin
    incr i;
    if !i < n && (s.[!i] = '+' || s.[!i] = '-') then incr i;
    digits () > 0 && !i = n
  end
  else false

let is_hex_digit (c : char) : bool = is_digit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

(* The digits of an integer in base 2 or 8 written again in hex, so
   float_of_string rounds it as it rounds any hex integer: each digit's
   bits, the bits padded at the front to whole hex digits. *)
let hex_of_digits ~(bits_a_digit : int) (digits : string) : string =
  let bits = Buffer.create (String.length digits * bits_a_digit) in
  String.iter
    (fun c ->
      let v = Char.code c - Char.code '0' in
      for b = bits_a_digit - 1 downto 0 do
        Buffer.add_char bits (if (v lsr b) land 1 = 1 then '1' else '0')
      done)
    digits;
  let pad = (4 - (Buffer.length bits mod 4)) mod 4 in
  let padded = String.make pad '0' ^ Buffer.contents bits in
  String.init (String.length padded / 4) (fun k ->
      let v = ref 0 in
      for b = 0 to 3 do
        v := (!v lsl 1) lor (if padded.[(4 * k) + b] = '1' then 1 else 0)
      done;
      "0123456789abcdef".[!v])

(* The number of a trimmed text with no sign. *)
let of_unsigned (s : string) : float =
  let n = String.length s in
  let prefixed letter = n > 2 && s.[0] = '0' && Char.lowercase_ascii s.[1] = letter in
  let rest () = String.sub s 2 (n - 2) in
  if s = "Infinity" then Float.infinity
  else if prefixed 'x' then (if all_from is_hex_digit s 2 then float_of_string ("0x" ^ rest ()) else Float.nan)
  else if prefixed 'o' then
    if all_from (fun c -> c >= '0' && c <= '7') s 2 then float_of_string ("0x" ^ hex_of_digits ~bits_a_digit:3 (rest ())) else Float.nan
  else if prefixed 'b' then
    if all_from (fun c -> c = '0' || c = '1') s 2 then float_of_string ("0x" ^ hex_of_digits ~bits_a_digit:1 (rest ())) else Float.nan
  else if is_unsigned_decimal s then float_of_string s
  else Float.nan

(* A sign is taken before a decimal or Infinity, never before a hex, octal
   or binary integer. *)
let is_prefixed_integer (s : string) : bool =
  String.length s > 1 && s.[0] = '0' && (match s.[1] with 'x' | 'X' | 'o' | 'O' | 'b' | 'B' -> true | _ -> false)

let of_text (text : string) : float =
  let s = trimmed_ends text ~trim_start:true ~trim_end:true in
  let n = String.length s in
  if n = 0 then 0.0
  else
    match s.[0] with
    | ('+' | '-') as sign ->
      let unsigned = String.sub s 1 (n - 1) in
      if is_prefixed_integer unsigned then Float.nan
      else
        let magnitude = of_unsigned unsigned in
        if sign = '-' then Float.neg magnitude else magnitude
    | _ -> of_unsigned s
