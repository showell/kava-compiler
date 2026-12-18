type t = float

let plus (a : t) b = a +. b
let times (a : t) b = a *. b
let negate (a : t) = -.a

let is_eq (a : t) b = a = b
let is_lt (a : t) b = a < b
let is_lte (a : t) b = a <= b
let is_gt (a : t) b = a > b
let is_gte (a : t) b = a >= b
let is_nan (a : t) = Float.is_nan a
let is_infinite (a : t) = classify_float a = FP_infinite
let div_by (a : t) b = a /. b
let div_floor_by (a : t) b = Float.floor (a /. b)
let minus (a : t) b = a -. b

let max (a : t) b = if a > b then a else b

let sqrt (a : t) = if a < 0.0 then Crash.crash "F64.sqrt of negative number" else Float.sqrt a

let pow (a : t) b = Float_math.pow a b

let abs (a : t) = Float.abs a

let sin (a : t) = Float_math.sin a
let cos (a : t) = Float_math.cos a
let tan (a : t) = Float_math.tan a
let atan (a : t) = Float_math.atan a

let to_f32_wrap (a : t) : F32.t = Int32.float_of_bits (Int32.bits_of_float a)

let rem_by (a : t) b = Float.rem a b
let div_trunc_by (a : t) b = Float.trunc (a /. b)

type to_u64_try_error = Out_of_range

let to_u64_try (a : t) : (int, to_u64_try_error) result =
  if not (Float.is_finite a) then Error Out_of_range
  else
    let truncated = Float.trunc a in
    if truncated < 0.0 || truncated >= 0x1p64 then Error Out_of_range
    else if not (Int_bound.holds truncated) then Crash.past_63_bits "F64.to_u64_try"
    else Ok (int_of_float truncated)

type to_u8_try_error = to_u64_try_error

let to_u8_try (a : t) : (int, to_u8_try_error) result =
  if not (Float.is_finite a) then Error Out_of_range
  else
    let truncated = Float.trunc a in
    if truncated < 0.0 || truncated > 255.0 then Error Out_of_range else Ok (int_of_float truncated)

let floor_to_u64_try (a : t) = to_u64_try (Float.floor a)

type floor_to_i64_try_error = Out_of_range

let floor_to_i64_try (a : t) : (int, floor_to_i64_try_error) result =
  if not (Float.is_finite a) then Error Out_of_range
  else
    let floored = Float.floor a in
    if floored < -0x1p63 || floored >= 0x1p63 then Error Out_of_range
    else if not (Int_bound.holds floored) then Crash.past_63_bits "F64.floor_to_i64_try"
    else Ok (int_of_float floored)

let powers_of_ten =
  let powers = Array.make 19 1L in
  for n = 1 to 18 do powers.(n) <- Int64.mul 10L powers.(n - 1) done;
  powers

let shortest x =
  let reads_back mantissa scale =
    mantissa > 0L && float_of_string (Int64.to_string mantissa ^ "e" ^ string_of_int scale) = x
  in
  let printed p =
    let text = Printf.sprintf "%.*e" (p - 1) x in
    let at_e = String.index text 'e' in
    let mantissa = Int64.of_string (String.concat "" (String.split_on_char '.' (String.sub text 0 at_e))) in
    (mantissa, int_of_string (String.sub text (at_e + 1) (String.length text - at_e - 1)) - (p - 1))
  in
  let digits17, scale17 = printed 17 in
  let power_of_ten n = powers_of_ten.(n) in
  let rounded p =
    if p = 17 then (digits17, scale17)
    else
      let unit = power_of_ten (17 - p) in
      let head = Int64.div digits17 unit in
      let rest = Int64.rem digits17 unit in
      let half = Int64.div unit 2L in
      let scale = scale17 + (17 - p) in
      if Int64.equal rest half then printed p
      else if Int64.compare rest half < 0 then (head, scale)
      else if Int64.equal (Int64.succ head) (power_of_ten p) then (power_of_ten (p - 1), scale + 1)
      else (Int64.succ head, scale)
  in
  let is_normal = x >= Float.min_float in
  let is_near mantissa scale =
    (not is_normal)
    ||
    let shift = scale - scale17 in
    shift >= 0 && shift <= 18
    && Int64.compare (Int64.abs (Int64.sub (Int64.mul mantissa (power_of_ten shift)) digits17)) 100L <= 0
  in
  let found mantissa scale = is_near mantissa scale && reads_back mantissa scale in
  let rec try_precision p =
    let mantissa, scale = rounded p in
    if found mantissa scale then (mantissa, scale)
    else if found (Int64.pred mantissa) scale then (Int64.pred mantissa, scale)
    else if found (Int64.succ mantissa) scale then (Int64.succ mantissa, scale)
    else if p < 17 then try_precision (p + 1)
    else (mantissa, scale)
  in
  let mantissa, scale = try_precision 1 in
  let digits = Int64.to_string mantissa in
  let rec trimmed n = if n > 1 && digits.[n - 1] = '0' then trimmed (n - 1) else n in
  let count = String.length digits in
  (String.sub digits 0 (trimmed count), scale + count - 1)

let to_str x =
  if Float.is_nan x then "nan"
  else if x = Float.infinity then "inf"
  else if x = Float.neg_infinity then "-inf"
  else
    let sign = if Float.sign_bit x then "-" else "" in
    if x = 0.0 then sign ^ "0"
    else
      let digits, exponent = shortest (Float.abs x) in
      let count = String.length digits in
      let point = exponent + 1 in
      let body =
        if point > 16 || point <= -4 then
          let mantissa =
            if count = 1 then digits else String.sub digits 0 1 ^ "." ^ String.sub digits 1 (count - 1)
          in
          mantissa ^ "e" ^ string_of_int (point - 1)
        else if point <= 0 then "0." ^ String.make (-point) '0' ^ digits
        else if point >= count then digits ^ String.make (point - count) '0'
        else String.sub digits 0 point ^ "." ^ String.sub digits point (count - point)
      in
      sign ^ body

let is_radix_digit radix c =
  let value =
    match c with
    | '0' .. '9' -> Char.code c - Char.code '0'
    | 'a' .. 'z' -> Char.code c - Char.code 'a' + 10
    | 'A' .. 'Z' -> Char.code c - Char.code 'A' + 10
    | _ -> 99
  in
  value < radix

let mantissa_exponent_length s off radix exponent_letter =
  let n = String.length s in
  let digit = is_radix_digit radix and decimal = is_radix_digit 10 in
  let rec mantissa i digits had_point =
    if i >= n then (i, digits)
    else
      let c = s.[i] in
      if digit c then mantissa (i + 1) (digits + 1) had_point
      else if c = '_' && i > off && digit s.[i - 1] && i + 1 < n && digit s.[i + 1] then
        mantissa (i + 1) digits had_point
      else if c = '.' && not had_point then mantissa (i + 1) digits true
      else (i, digits)
  in
  let index, digits = mantissa off 0 false in
  if digits = 0 then 0
  else if index < n && Char.lowercase_ascii s.[index] = exponent_letter then
    let signed = index + 1 in
    let cursor = if signed < n && (s.[signed] = '-' || s.[signed] = '+') then signed + 1 else signed in
    if cursor < n && decimal s.[cursor] then
      let rec exponent i =
        if i >= n then i
        else if decimal s.[i] then exponent (i + 1)
        else if s.[i] = '_' && decimal s.[i - 1] && i + 1 < n && decimal s.[i + 1] then exponent (i + 1)
        else i
      in
      exponent cursor - off
    else index - off
  else index - off

let starts_with_ignoring_case s off word =
  let k = String.length word in
  String.length s - off >= k && String.lowercase_ascii (String.sub s off k) = word

let token_length s =
  let n = String.length s in
  let start = if n > 0 && (s.[0] = '-' || s.[0] = '+') then 1 else 0 in
  let hex =
    if n - start >= 2 && s.[start] = '0' && (s.[start + 1] = 'x' || s.[start + 1] = 'X') then
      mantissa_exponent_length s (start + 2) 16 'p'
    else 0
  in
  if hex <> 0 then start + 2 + hex
  else
    let decimal = mantissa_exponent_length s start 10 'e' in
    if decimal <> 0 then start + decimal
    else if starts_with_ignoring_case s start "infinity" then start + 8
    else if starts_with_ignoring_case s start "inf" then start + 3
    else if starts_with_ignoring_case s start "nan" then start + 3
    else 0

type from_str_error = Bad_num_str

let from_str s : (float, from_str_error) result =
  let n = String.length s in
  if n = 0 || token_length s <> n then Error Bad_num_str
  else
    let start = if s.[0] = '-' || s.[0] = '+' then 1 else 0 in
    let negative = s.[0] = '-' in
    let word = String.lowercase_ascii (String.sub s start (n - start)) in
    if word = "inf" || word = "infinity" then Ok (if negative then Float.neg_infinity else Float.infinity)
    else if word = "nan" then Ok Float.nan
    else
      let plain = String.concat "" (String.split_on_char '_' s) in
      match float_of_string_opt plain with
      | None -> Crash.unsupported ("F64.from_str of " ^ s)
      | Some value -> if Float.is_finite value then Ok value else Error Bad_num_str
