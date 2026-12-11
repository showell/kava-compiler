(* Generated from kava/roc/Edits.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type edit = { start : int; end_ : int; text : Rstr.t }

type side = Spaces_before | Spaces_after

type cut = { start : int; end_ : int; side : side }

type order_of_result = 
(* port-suspect 2 anonymous-union-type: named for the union order_of takes as result (Roc line 96) *)
Before | Same | After

type order_of_argument = 
(* port-suspect 2 anonymous-record-type: named for the record order_of takes as argument (Roc line 92) *)
{ edit : edit; order : int }

type text_with_error = 
(* port-suspect 2 anonymous-union-type: named for the union text_with takes as error (Roc line 118) *)
Overlapping of int

type blank_additions_error = 
(* port-suspect 2 anonymous-union-type: named for the union blank_additions takes as error (Roc line 149) *)
Unblankable of int

let insertion (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 28) *)
at : int) (text : Rstr.t) : edit =
({ start = at; end_ = at; text = text } : edit)

let is_space_at (src : int Rlist.t) (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 82) *)
at : int) : bool =
(match (Rlist.get (src) (at)) with
| Ok (byte) -> ((((U8.is_eq (byte) (32 (* ' ' *)))) || ((((U8.is_eq (byte) (9 (* '\t' *)))) || ((U8.is_eq (byte) (13 (* '\r' *))))))))
| Error (Out_of_bounds) -> (false))

let deletion (src : int Rlist.t) (cut : cut) : edit =
begin
let start = (cut : cut).start in

(* port-suspect 1 keyword-rename: end is an OCaml keyword (Roc line 47) *)
let end_ = (cut : cut).end_ in
let before = (start) in
let rec loop_1 before =
(if (((U64.is_gt (before) (0))) && ((is_space_at (src) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 49) *)
(U64.minus (before) (1)))))) then (begin
let before = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 50) *)
(U64.minus (before) (1)) in
(loop_1 (before))
end)
else (let after = (end_) in
let rec loop_2 after =
(if (is_space_at (src) (after)) then (begin
let after = (U64.plus (after) (1)) in
(loop_2 (after))
end)
else (let starts_line = (((U64.is_eq (before) (0))) || ((((Rlist.get (src) (
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 56) *)
(U64.minus (before) (1))))) = (Ok (10 (* '\n' *)))))) in
let ends_line = (((U64.is_gte (after) ((Rlist.len (src))))) || ((((Rlist.get (src) (after))) = (Ok (10 (* '\n' *)))))) in
(if ((starts_line) && (ends_line)) then (begin
({ start = before; end_ = after; text = "" } : edit)
end)
else (begin
(match (cut).side with
| Spaces_before -> (({ start = before; end_ = end_; text = "" } : edit))
| Spaces_after -> (({ start = start; end_ = after; text = "" } : edit)))
end))))
in
loop_2 after))
in
loop_1 before
end

let order_of (left : order_of_argument) (right : order_of_argument) : order_of_result =
begin
(if (U64.is_lt (((left).edit : edit).start) (((right).edit : edit).start)) then (begin
Before
end)
else ((if (U64.is_gt (((left).edit : edit).start) (((right).edit : edit).start)) then (begin
After
end)
else ((if (((U64.is_eq (((left).edit : edit).end_) (((left).edit : edit).start))) && ((U64.is_gt (((right).edit : edit).end_) (((right).edit : edit).start)))) then (begin
Before
end)
else ((if (((U64.is_eq (((right).edit : edit).end_) (((right).edit : edit).start))) && ((U64.is_gt (((left).edit : edit).end_) (((left).edit : edit).start)))) then (begin
After
end)
else ((if (U64.is_lt ((left).order) ((right).order)) then (begin
Before
end)
else ((if (U64.is_gt ((left).order) ((right).order)) then (begin
After
end)
else (begin
Same
end))))))))))))
end

let text_with (src : int Rlist.t) (edits : edit Rlist.t) : (Rstr.t, text_with_error) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 119) *)
let exception Early_return of (Rstr.t, text_with_error) result in
try
begin
let numbered = ref (Rlist.empty) in
let count = ref (0) in
Rlist.iter (edits) (fun each ->
begin
numbered := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 123) *)
(Rlist.append (!numbered) (({ edit = each; order = !count } : order_of_argument)));
count := ((!count) + (1));
()
end);
let ordered = (Rlist.sort_with ~before:Before ~same:Same (!numbered) (order_of)) in
let out = ref (Rlist.empty) in
let at = ref (0) in
Rlist.iter (ordered) (fun each ->
begin
let change = (each).edit in
(if (U64.is_lt ((change : edit).start) (!at)) then (begin
raise (Early_return (Error (Overlapping ((change : edit).start))))
end));
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 134) *)
(Rlist.concat (!out) ((Rlist.sublist (src) ~start:(!at) ~len:(
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 134) *)
(U64.minus ((change : edit).start) (!at))))));
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 135) *)
(Rlist.concat (!out) ((Rstr.to_utf8 ((change).text))));
let removed = (Rlist.sublist (src) ~start:((change : edit).start) ~len:(
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 136) *)
(U64.minus ((change : edit).end_) ((change : edit).start)))) in
out := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 137) *)
(Rlist.concat (!out) ((Rlist.keep_if (removed) ((fun byte ->
(U8.is_eq (byte) (10 (* '\n' *))))))));
at := (change : edit).end_;
()
end);
out := (Rlist.concat (!out) ((Rlist.sublist (src) ~start:(!at) ~len:(
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 140) *)
(U64.minus ((Rlist.len (src))) (!at))))));
Ok (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 141) *)
(match (Rstr.from_utf8 (!out)) with Ok value -> value | Error _ -> (Crash.crash "Edits.text_with: edits cut only between characters")))
end
with Early_return value -> value

let blank_additions (src : int Rlist.t) (edits : edit Rlist.t) : (Rstr.t, blank_additions_error) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 150) *)
let exception Early_return of (Rstr.t, blank_additions_error) result in
try
begin
let out = ref (src) in
Rlist.iter (edits) (fun each ->
begin
(if (not ((Rstr.is_empty ((each).text)))) then (begin
raise (Early_return (Error (Unblankable ((each : edit).start))))
end));
let at = ref ((each : edit).start) in
while (U64.is_lt (!at) ((each : edit).end_)) do
begin
(if (((Rlist.get (!out) (!at))) <> (Ok (10 (* '\n' *)))) then (begin
out := 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 159) *)
(match (Rlist.set (!out) (!at) (32 (* ' ' *))) with Ok value -> value | Error _ -> (Crash.crash "Edits.blank_additions: an edit's bytes are the program's"));
()
end));
at := (U64.plus (!at) (1));
()
end
done;
()
end);
let whole = "Edits.blank_additions: a space stands for whole characters" in
Ok (
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 168) *)
(match (Rstr.from_utf8 (!out)) with Ok value -> value | Error _ -> (Crash.crash whole)))
end
with Early_return value -> value
