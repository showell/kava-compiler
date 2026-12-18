type t = int

let plus a b =
  let r = a + b in
  if r < 0 then Crash.past_63_bits "U64.plus" else r

let minus a b = if b > a then Crash.crash "U64.minus: the answer is below 0" else a - b
let min (a : t) b = if a < b then a else b

let div_trunc_by a b = if b = 0 then Crash.crash "U64.div_trunc_by: division by zero" else a / b
let minus_saturated a b = if b > a then 0 else a - b

let to_i64_wrap (a : t) = a

let is_eq (a : t) b = a = b
let is_lt (a : t) b = a < b
let is_lte (a : t) b = a <= b
let is_gt (a : t) b = a > b
let is_gte (a : t) b = a >= b

let to_str (a : t) = string_of_int a

let times a b = if a <> 0 && b > max_int / a then Crash.past_63_bits "U64.times" else a * b

let max (a : t) b = if a > b then a else b

let to_f64 (a : t) = float_of_int a

let until (a : t) (b : t) : t Seq.t = Seq.init (if b > a then b - a else 0) (fun i -> a + i)

type from_str_error = Bad_num_str

let from_str s : (t, from_str_error) result =
  let n = String.length s in
  let signed = n > 0 && (s.[0] = '-' || s.[0] = '+') in
  let negative = n > 0 && s.[0] = '-' in
  let body = if signed then String.sub s 1 (n - 1) else s in
  if body = "" || body.[0] = '-' || body.[0] = '+' then Error Bad_num_str
  else
    match I64.from_str body with
    | Ok v -> if negative && v <> 0 then Error Bad_num_str else Ok v
    | exception Crash.Crash _ when negative -> Error Bad_num_str
    | exception Crash.Crash why when String.starts_with ~prefix:"I64" why -> Crash.crash ("U64" ^ String.sub why 3 (String.length why - 3))
    | Error I64.Bad_num_str ->
      let digits = String.concat "" (String.split_on_char '_' body) in
      let well_formed =
        digits <> "" && String.for_all I64.is_digit digits && body.[0] <> '_' && body.[String.length body - 1] <> '_'
        && not (Rstr.contains body "__")
      in
      let rec first_nonzero i = if i < String.length digits - 1 && digits.[i] = '0' then first_nonzero (i + 1) else i in
      let magnitude = if digits = "" then "" else String.sub digits (first_nonzero 0) (String.length digits - first_nonzero 0) in
      if negative || (not well_formed) || I64.above magnitude "18446744073709551615" then Error Bad_num_str
      else Crash.past_63_bits ("U64.from_str of " ^ s)
