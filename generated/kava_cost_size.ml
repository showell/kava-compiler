(* Generated from kava/roc/KavaCostSize.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type atom_measure = 
(* port-suspect 2 anonymous-union-type: named for the union in Atom's field measure (Roc line 18) *)
Value | Length

type atom = { root : Rstr.t; measure : atom_measure }

type term = Plain of atom | Difference of { larger : atom; smaller : Rstr.t }

type claim_size = { text : Rstr.t; terms : term Rlist.t }

type parse_error = 
(* port-suspect 2 anonymous-union-type: named for the union parse takes as error (Roc line 21) *)
Not_a_sum

let is_word_byte (byte : int) : bool =
begin
let is_letter = (((((U8.is_gte (byte) (97 (* 'a' *)))) && ((U8.is_lte (byte) (122 (* 'z' *)))))) || ((((U8.is_gte (byte) (65 (* 'A' *)))) && ((U8.is_lte (byte) (90 (* 'Z' *))))))) in
((is_letter) || ((((((U8.is_gte (byte) (48 (* '0' *)))) && ((U8.is_lte (byte) (57 (* '9' *)))))) || ((((U8.is_eq (byte) (95 (* '_' *)))) || ((U8.is_eq (byte) (36 (* '$' *)))))))))
end

let is_word (text : Rstr.t) : bool =
begin
let bytes = (Rstr.to_utf8 (text)) in
(match (Rlist.first (bytes)) with
| Ok (first) -> (begin
let is_digit = (((U8.is_gte (first) (48 (* '0' *)))) && ((U8.is_lte (first) (57 (* '9' *))))) in
(((not (is_digit))) && ((Rlist.all (bytes) (is_word_byte))))
end)
| Error (_) -> (false))
end

let atom_of (text : Rstr.t) : (atom, parse_error) result =
(match (Rlist.first_items (Rstr.split_on (text) (".")) 3) with
| [word] when (is_word (word)) -> (Ok (({ root = word; measure = Value } : atom)))
| [word; "length"] when (is_word (word)) -> (Ok (({ root = word; measure = Length } : atom)))
| _ -> (Error (Not_a_sum)))

let without_spaces (text : Rstr.t) : Rstr.t =
begin
let kept = (Rlist.drop_if ((Rstr.to_utf8 (text))) ((fun byte ->
(U8.is_eq (byte) (32 (* ' ' *)))))) in

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 135) *)
(match (Rstr.from_utf8 (kept)) with Ok value -> value | Error _ -> (Crash.crash "KavaCostSize.without_spaces: UTF-8 less its spaces is UTF-8"))
end

let parse (text : Rstr.t) : (claim_size, parse_error) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 22) *)
let exception Early_return of (claim_size, parse_error) result in
try
begin
let terms = ref (Rlist.empty) in
Rlist.iter ((Rstr.split_on ((without_spaces (text))) ("+"))) (fun piece ->
begin
let term = (match (Rlist.first_items (Rstr.split_on (piece) ("-")) 3) with
| [plain] -> (Plain ((match (atom_of (plain)) with Ok value -> value | Error error -> raise (Early_return (Error error)))))
| [larger; smaller] when (is_word (smaller)) -> (begin
(Difference { larger = (match (atom_of (larger)) with Ok value -> value | Error error -> raise (Early_return (Error error))); smaller = smaller })
end)
| _ -> ((raise (Early_return (Error (Not_a_sum)))))) in
terms := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 32) *)
(Rlist.append (!terms) (term));
()
end);
Ok (({ text = text; terms = !terms } : claim_size))
end
with Early_return value -> value

let unread_text (text : Rstr.t) : Rstr.t =
begin
let sum = "a sum of names and `.length`s, `xs.length + k`" in
let proved = "the function's `requires` proves `0 <= b` and `b <= a`" in
let difference = ("a difference `a - b` only when " ^ (proved)) in
("the claim's size `" ^ (text) ^ "` isn't " ^ (sum) ^ ", or " ^ (difference) ^ ": write the size as one")
end
