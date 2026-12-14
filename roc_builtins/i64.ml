(* Roc's I64 as an OCaml int. Roc's limits (-2^63 and 2^63 - 1) lie past
   OCaml's 63 bits, so any answer that would leave the int's range is refused
   (Crash.past_63_bits), never wrapped: Roc's own crashes are past it. One
   exception is outside this module: a transpiled I64 or U64 literal past
   2^62 - 1 is written raw (the `Integer` case of the deleted transpiler's translate.ml, in git history at f490236), and OCaml
   reads a decimal 2^62 as min_int and wraps a hex literal up to 2^63 - 1
   silently (docs/builtins.md, "Open decision for the backends"). *)

type t = int

let plus a b =
  let r = a + b in
  if (a >= 0) = (b >= 0) && (r >= 0) <> (a >= 0) then Crash.past_63_bits "I64.plus" else r

let minus a b =
  let r = a - b in
  if (a >= 0) <> (b >= 0) && (r >= 0) <> (a >= 0) then Crash.past_63_bits "I64.minus" else r

let negate a = if a = min_int then Crash.past_63_bits "I64.negate" else -a
let abs a = if a = min_int then Crash.past_63_bits "I64.abs" else Stdlib.abs a

(* A negative I64 reads as a U64 of 2^63 or more, past 63 bits. *)
let to_u64_wrap a = if a < 0 then Crash.past_63_bits "I64.to_u64_wrap" else a

let to_str = string_of_int

(* Roc's I64.to_f64: the nearest double, as OCaml's float_of_int rounds. *)
let to_f64 (a : t) = float_of_int a

let is_eq (a : t) b = a = b
let is_lt (a : t) b = a < b
let is_lte (a : t) b = a <= b
let is_gt (a : t) b = a > b
let is_gte (a : t) b = a >= b

let is_digit c = c >= '0' && c <= '9'

(* Whether [digits] (no leading zeros) as a number is above [limit]. *)
let above digits limit =
  let n = String.length digits and m = String.length limit in
  n > m || (n = m && String.compare digits limit > 0)

(* Roc's I64.from_str (src/builtins/num.zig, intPrefixLen) reads a sign, then
   decimal digits with `_` only between two digits, then an optional
   exponent (`1e3` is 1000), or else a 0b, 0o or 0x radix token. The port
   reads the plain decimal form exactly, refuses a whole exponent or radix
   token (Crash.unsupported) rather than answer differently from Roc, and
   gives Err(Bad_num_str) for any other text, as Roc does. *)
type from_str_error = Bad_num_str

(* min_int's digits without its sign: the int's width is the target's
   (2^62 natively, 2^31 under js_of_ocaml, 2^30 under wasm_of_ocaml). *)
let min_int_magnitude =
  let text = string_of_int min_int in
  String.sub text 1 (String.length text - 1)

let from_str s : (int, from_str_error) result =
  let n = String.length s in
  let start = if n > 0 && (s.[0] = '-' || s.[0] = '+') then 1 else 0 in
  let negative = start = 1 && s.[0] = '-' in
  let has_radix =
    n - start >= 2 && s.[start] = '0'
    && (match s.[start + 1] with 'b' | 'B' | 'o' | 'O' | 'x' | 'X' -> true | _ -> false)
  in
  (* The end of a run `D (_ D)*` of [radix] digits from [i]; [i] when none. *)
  let rec run i radix =
    let digit c = match c with
      | '0' .. '9' -> Char.code c - 48 < radix
      | 'a' .. 'f' -> radix = 16
      | 'A' .. 'F' -> radix = 16
      | _ -> false
    in
    if i < n && digit s.[i] then
      if i + 2 < n && s.[i + 1] = '_' && digit s.[i + 2] then run (i + 2) radix else run (i + 1) radix
    else i
  in
  let radix_form =
    has_radix
    &&
    let radix = match s.[start + 1] with 'b' | 'B' -> 2 | 'o' | 'O' -> 8 | _ -> 16 in
    let after = run (start + 2) radix in
    after > start + 2 && after = n
  in
  let exponent_form =
    let mantissa_end = run start 10 in
    mantissa_end > start && mantissa_end < n
    && (s.[mantissa_end] = 'e' || s.[mantissa_end] = 'E')
    &&
    let signed = mantissa_end + 1 in
    let digits_at = if signed < n && (s.[signed] = '-' || s.[signed] = '+') then signed + 1 else signed in
    let after = run digits_at 10 in
    after > digits_at && after = n
  in
  if radix_form || exponent_form then Crash.unsupported ("I64.from_str of " ^ s)
  else
    let digits = Buffer.create n in
    let rec scan i =
      if i >= n then i > start
      else if is_digit s.[i] then (Buffer.add_char digits s.[i]; scan (i + 1))
      else if s.[i] = '_' && i > start && is_digit s.[i - 1] && i + 1 < n && is_digit s.[i + 1] then scan (i + 1)
      else false
    in
    if not (scan start) then Error Bad_num_str
    else
      let all = Buffer.contents digits in
      let rec first_nonzero i = if i < String.length all - 1 && all.[i] = '0' then first_nonzero (i + 1) else i in
      let from = first_nonzero 0 in
      let magnitude = String.sub all from (String.length all - from) in
      if above magnitude (if negative then "9223372036854775808" else "9223372036854775807") then Error Bad_num_str
      else if above magnitude (if negative then min_int_magnitude else string_of_int max_int) then
        Crash.past_63_bits ("I64.from_str of " ^ s)
      else if negative && magnitude = min_int_magnitude then Ok min_int
      else if negative then Ok (- int_of_string magnitude)
      else Ok (int_of_string magnitude)

