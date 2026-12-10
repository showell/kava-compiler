(* Cut over from the transpiler's output for js/roc/NumberText.roc at commit
   18dec86; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). The suspicion markers are where improvement starts. *)

(* A number's text as JavaScript's Number#toString writes it, for the
   parser's fault texts and property keys: Roc's shortest round-trip digits
   (F64.to_str), laid out by JavaScript's rules (plain up to 21 digits
   before the point, `0.000ddd` down to 6 zeros, else `d.ddde+x`).

   The decimal point's place comes from the program's own number, so its
   arithmetic stays the library's checked I64 (docs/GATES.md, the number
   divergence report). The digits are a string of ASCII digits. *)

open Roc

(* A number's significant digits, no leading or trailing zeros, and where
   the decimal point falls among them: the value is 0.digits × 10^point. *)
type digits = { digits : string; point : int }

(* [text]'s first [n] bytes, all of them when it is shorter. *)
let prefix text n = String.sub text 0 (min n (String.length text))

(* [text] without its first [n] bytes; empty when it is shorter. *)
let drop text n = if n >= String.length text then "" else String.sub text n (String.length text - n)

(* [text] split at the first [separator]: the parts before and after, or
   the whole text and none. *)
let split_at text separator =
  match String.index_opt text separator with
  | Some at -> (String.sub text 0 at, Some (drop text (at + 1)))
  | None -> (text, None)

let digits_of number =
  let mantissa, exponent_text = split_at (F64.to_str number) 'e' in
  let exponent =
    match exponent_text with
    | None -> 0
    | Some text -> (
      match I64.from_str text with
      | Ok value -> value
      | Error _ -> Crash.crash "NumberText.digits_of: F64.to_str wrote an exponent that is no integer")
  in
  let whole, fraction = split_at mantissa '.' in
  let all = whole ^ Option.value fraction ~default:"" in
  let length = String.length all in
  let rec leading i = if i < length && all.[i] = '0' then leading (i + 1) else i in
  let leading_zeros = leading 0 in
  let rec significant n = if n > leading_zeros && all.[n - 1] = '0' then significant (n - 1) else n in
  let digits = String.sub all leading_zeros (significant length - leading_zeros) in
  { digits; point = I64.plus (I64.minus (String.length whole) leading_zeros) exponent }

let text_for_positive x =
  let { digits; point } = digits_of x in
  let digit_count = String.length digits in
  if digit_count <= point && point <= 21 then digits ^ String.make (I64.minus point digit_count) '0'
  else if 0 < point && point <= 21 then prefix digits point ^ "." ^ drop digits point
  else if -6 < point && point <= 0 then "0." ^ String.make (I64.negate point) '0' ^ digits
  else
    let exponent = I64.minus point 1 in
    let sign = if exponent < 0 then "-" else "+" in
    let rest = drop digits 1 in
    let mantissa = if rest = "" then prefix digits 1 else prefix digits 1 ^ "." ^ rest in
    mantissa ^ "e" ^ sign ^ I64.to_str (I64.abs exponent)

let text_for number =
  if Float.is_nan number then "NaN"
  else if number = Float.infinity then "Infinity"
  else if number = Float.neg_infinity then "-Infinity"
  else if number = 0.0 then "0"
  else if number < 0.0 then "-" ^ text_for_positive (-.number)
  else text_for_positive number
