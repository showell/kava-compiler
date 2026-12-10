(* Cut over from the transpiler's output for js/roc/NumberText.roc at commit
   18dec86; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). The suspicion markers are where improvement starts. *)

open Roc

type digits = { digits : int Rlist.t; point : int }

let is_zero_at (bytes : int Rlist.t) (position : int) : bool =
(match (Rlist.get (bytes) (position)) with
| Ok (byte) -> ((U8.is_eq (byte) (48 (* '0' *))))
| Error (Out_of_bounds) -> (false))

let leading_zero_count (bytes : int Rlist.t) : int =
begin
let i = (0) in
let rec loop_1 i =
(if (is_zero_at (bytes) (i)) then (begin
let i = (U64.plus (i) (1)) in
(loop_1 (i))
end)
else (i))
in
loop_1 i
end

let without_trailing_zeros (bytes : int Rlist.t) : int Rlist.t =
begin
let n = ((Rlist.len (bytes))) in
let rec loop_1 n =
(if (((U64.is_gt (n) (0))) && ((is_zero_at (bytes) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 69) *)
(U64.minus (n) (1)))))) then (begin
let n = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 70) *)
(U64.minus (n) (1)) in
(loop_1 (n))
end)
else ((Rlist.sublist (bytes) ~start:(0) ~len:(n))))
in
loop_1 n
end

let digits_of (number : float) : digits =
begin
let text = (F64.to_str (number)) in
let (mantissa, exponent) = (match (Rstr.split_first (text) ("e")) with
| Ok (({ before = 
(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 35) *)
before; after = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 35) *)
after; _ } : Rstr.split)) -> ((before, 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 37) *)
(match (I64.from_str (after)) with Ok value -> value | Error _ -> (Crash.crash "NumberText.digits_of: F64.to_str wrote an exponent that is no integer"))))
| Error (No_delimiter) -> ((text, 0))) in
let (whole, fraction) = (match (Rstr.split_first (mantissa) (".")) with
| Ok (({ before = 
(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 42) *)
before; after = 
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 42) *)
after; _ } : Rstr.split)) -> ((let evaluated_1 = (Rstr.to_utf8 (before)) in
let evaluated_2 = (Rstr.to_utf8 (after)) in
(evaluated_1, evaluated_2)))
| Error (No_delimiter) -> (((Rstr.to_utf8 (mantissa)), Rlist.empty))) in
let all = (Rlist.concat (whole) (fraction)) in
let leading = (leading_zero_count (all)) in
let trimmed = (without_trailing_zeros ((Rlist.drop_first (all) (leading)))) in
({ digits = trimmed; point = (I64.plus ((let evaluated_1 = (U64.to_i64_wrap ((Rlist.len (whole)))) in
let evaluated_2 = (U64.to_i64_wrap (leading)) in
(I64.minus (evaluated_1) (evaluated_2)))) (exponent)) } : digits)
end

let text_for_positive (x : float) : Rstr.t =
begin
let ({ digits = digits; point = point; _ } : digits) = (digits_of (x)) in
let digit_count = (U64.to_i64_wrap ((Rlist.len (digits)))) in
let text = (if (((I64.is_lte (digit_count) (point))) && ((I64.is_lte (point) (21)))) then (begin
(Rlist.concat (digits) ((Rlist.repeat (48 (* '0' *)) ((I64.to_u64_wrap ((I64.minus (point) (digit_count))))))))
end)
else ((if (((I64.is_lt (0) (point))) && ((I64.is_lte (point) (21)))) then (begin

(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 82) *)
let at = (I64.to_u64_wrap (point)) in
(let evaluated_1 = (Rlist.append ((Rlist.sublist (digits) ~start:(0) ~len:(at))) (46 (* '.' *))) in
let evaluated_2 = (Rlist.drop_first (digits) (at)) in
(Rlist.concat (evaluated_1) (evaluated_2)))
end)
else ((if (((I64.is_lt (-6) (point))) && ((I64.is_lte (point) (0)))) then (begin
(Rlist.concat ((Rlist.concat ((Rlist.of_list [ 48 (* '0' *); 46 (* '.' *) ])) ((Rlist.repeat (48 (* '0' *)) ((I64.to_u64_wrap ((I64.negate (point))))))))) (digits))
end)
else (begin
let exponent = (I64.minus (point) (1)) in
let sign = (if (I64.is_lt (exponent) (0)) then (begin
"-"
end)
else (begin
"+"
end)) in
let first = (Rlist.sublist (digits) ~start:(0) ~len:(1)) in
let rest = (Rlist.drop_first (digits) (1)) in
let mantissa = (if (Rlist.is_empty (rest)) then (begin
first
end)
else (begin
(Rlist.concat ((Rlist.append (first) (46 (* '.' *)))) (rest))
end)) in
(Rlist.concat (mantissa) ((Rstr.to_utf8 (("e" ^ (sign) ^ ((I64.to_str ((I64.abs (exponent))))))))))
end)))))) in

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 102) *)
(match (Rstr.from_utf8 (text)) with Ok value -> value | Error _ -> (Crash.crash "NumberText.text_for_positive: digits are ASCII"))
end

let text_for (number : float) : Rstr.t =
(if (F64.is_nan (number)) then (begin
"NaN"
end)
else ((if (F64.is_infinite (number)) then (begin
(if (F64.is_gt (number) (0.0)) then (begin
"Infinity"
end)
else (begin
"-Infinity"
end))
end)
else ((if (F64.is_eq (number) (0.0)) then (begin
"0"
end)
else ((if (F64.is_lt (number) (0.0)) then (begin
("-" ^ ((text_for_positive ((F64.negate (number))))))
end)
else (begin
(text_for_positive (number))
end))))))))
