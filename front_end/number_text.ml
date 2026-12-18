open Roc

type digits = { digits : string; point : int }

let prefix text n = String.sub text 0 (min n (String.length text))

let drop text n = if n >= String.length text then "" else String.sub text n (String.length text - n)

let split_at text separator =
  match String.index_opt text separator with
  | Some at -> (String.sub text 0 at, Some (drop text (at + 1)))
  | None -> (text, None)

let significant_digits number =
  let mantissa, exponent_text = split_at (F64.to_str number) 'e' in
  let exponent =
    match exponent_text with
    | None -> 0
    | Some text -> (
      match I64.from_str text with
      | Ok value -> value
      | Error _ -> invalid_arg "Number_text.significant_digits: F64.to_str wrote an exponent that is no integer")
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
  let { digits; point } = significant_digits x in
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

let number_text number =
  if Float.is_nan number then "NaN"
  else if number = Float.infinity then "Infinity"
  else if number = Float.neg_infinity then "-Infinity"
  else if number = 0.0 then "0"
  else if number < 0.0 then "-" ^ text_for_positive (-.number)
  else text_for_positive number
