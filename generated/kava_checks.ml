(* Generated from kava/roc/KavaChecks.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type clause = { text : Rstr.t; code : Rstr.t; line : int }

type parameter_hold = 
(* port-suspect 2 anonymous-union-type: named for the union in Parameter's field hold (Roc line 30) *)
Shared | Owned | Lent | In_out

type parameter_name = 
(* port-suspect 2 anonymous-union-type: named for the union in Parameter's field name (Roc line 28) *)
Named of Rstr.t | Patterned

type parameter_shape = 
(* port-suspect 2 anonymous-union-type: named for the union in Parameter's field shape (Roc line 29) *)
Typed of Kava_types.shape * Rstr.t | Untyped

type parameter = { name : parameter_name; shape : parameter_shape; hold : parameter_hold; rest : bool; line : int; index : int }

type old = { local : Rstr.t; code : Rstr.t }

type contract_result = 
(* port-suspect 2 anonymous-union-type: named for the union in Contract's field result (Roc line 57) *)
Typed of Kava_types.shape * Rstr.t * int | Void | Untyped

type contract = { parameters : parameter Rlist.t; result : contract_result; required : clause Rlist.t; ensured : clause Rlist.t; invariants : clause Rlist.t; olds : old Rlist.t }

type failure = { file : Rstr.t; what : Rstr.t; line : int }

type edge_guard = { position : int; test : Rstr.t; what : Rstr.t; line : int }

type handed_over_argument = 
(* port-suspect 2 anonymous-record-type: named for the record handed_over takes as argument (Roc line 40) *)
{ file : Rstr.t; name : Rstr.t; line : int }

let string_literal (text : Rstr.t) : Rstr.t =
begin
let out = ((Rlist.of_list [ 34 (* '"' *) ])) in
let out = Rlist.fold_left (fun out byte ->
begin
let out = (match byte with
| 34 (* '"' *) -> (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 81) *)
(Rlist.concat (out) ((Rlist.of_list [ 92 (* '\\' *); 34 (* '"' *) ]))))
| 92 (* '\\' *) -> (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 82) *)
(Rlist.concat (out) ((Rlist.of_list [ 92 (* '\\' *); 92 (* '\\' *) ]))))
| 10 (* '\n' *) -> (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 83) *)
(Rlist.concat (out) ((Rlist.of_list [ 92 (* '\\' *); 110 (* 'n' *) ]))))
| _ -> (
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 84) *)
(Rlist.append (out) (byte)))) in
out
end) out ((Rstr.to_utf8 (text))) in
let why = "KavaChecks.string_literal: escapes keep whole characters" in

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 88) *)
(match (Rstr.from_utf8 ((Rlist.append (out) (34 (* '"' *))))) with Ok value -> value | Error _ -> (Crash.crash why))
end

let handed_over (handing : handed_over_argument) : Rstr.t =
begin
let place = (((handing : handed_over_argument).file) ^ ", line " ^ ((U64.to_str ((handing : handed_over_argument).line)))) in
let spent = (((handing : handed_over_argument).name) ^ " is spent: it was handed over") in
let said = (string_literal (("kava: " ^ (spent) ^ " (" ^ (place) ^ ")"))) in
("((v) => (" ^ ((handing : handed_over_argument).name) ^ " = $kava_poison(" ^ (said) ^ "), v))($kava_live(" ^ ((handing : handed_over_argument).name) ^ "))")
end

let guard (test : Rstr.t) (failure : failure) : Rstr.t =
begin
let place = (((failure : failure).file) ^ ", line " ^ ((U64.to_str ((failure : failure).line)))) in
let said = (string_literal (("kava: " ^ ((failure : failure).what) ^ " failed (" ^ (place) ^ ")"))) in
("if (!(" ^ (test) ^ ")) $kava_fail(" ^ (said) ^ ");")
end

(* port-suspect 4 long-function: 47 lines (Roc line 102) *)
let entry_checks (file : Rstr.t) (contract : contract) : Rstr.t =
begin
let parts = ref (Rlist.empty) in
Rlist.iter ((contract).parameters) (fun parameter ->
begin
(match ((parameter : parameter).name, (parameter).shape) with
| (Named (name), Typed (shape, text)) -> (begin
parts := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 107) *)
(Rlist.append (!parts) ((guard ((Kava_types.check_of (shape) (name))) (({ file = file; what = ("type " ^ (name) ^ ": " ^ (text)); line = (parameter : parameter).line } : failure)))));
()
end)
| _ -> (()))
end);
Rlist.iter ((contract).required) (fun clause ->
begin
parts := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 122) *)
(Rlist.append (!parts) ((guard ((clause : clause).code) (({ file = file; what = ("requires " ^ ((clause).text)); line = (clause : clause).line } : failure)))));
()
end);
Rlist.iter ((contract).olds) (fun old ->
begin
parts := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 134) *)
(Rlist.append (!parts) (("const " ^ ((old).local) ^ " = (" ^ ((old : old).code) ^ ");")));
()
end);
Rlist.iter ((contract).parameters) (fun parameter ->
begin
(match ((parameter : parameter).name, (parameter).hold) with
| (Named (name), Lent) -> (begin
let written = ("lent " ^ (name) ^ " failed: it was written") in
let place = ((file) ^ ", line " ^ ((U64.to_str ((parameter : parameter).line)))) in
let said = (string_literal (("kava: " ^ (written) ^ " (" ^ (place) ^ ")"))) in
parts := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 142) *)
(Rlist.append (!parts) (((name) ^ " = $kava_lend(" ^ (name) ^ ", " ^ (said) ^ ");")));
()
end)
| _ -> (()))
end);
(Rstr.join_with (!parts) (" "))
end

let edge_guards (contract : contract) : edge_guard Rlist.t =
begin
let guards = ref (Rlist.empty) in
let position = ref (0) in
Rlist.iter ((contract).parameters) (fun parameter ->
begin
(match ((parameter : parameter).name, (parameter).shape) with
| (Named (name), Typed (shape, text)) -> (begin
let subject = (if (parameter).rest then (begin
("$kava_a.slice(" ^ ((U64.to_str (!position))) ^ ")")
end)
else (begin
("$kava_a[" ^ ((U64.to_str (!position))) ^ "]")
end)) in
guards := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 177) *)
(Rlist.append (!guards) (({ position = !position; test = (Kava_types.check_of (shape) (subject)); what = ("type " ^ (name) ^ ": " ^ (text)); line = (parameter : parameter).line } : edge_guard)));
()
end)
| _ -> (()));
position := ((!position) + (1));
()
end);
!guards
end

(* port-suspect 4 long-function: 41 lines (Roc line 231) *)
let exit_checks (file : Rstr.t) (contract : contract) : Rstr.t =
begin
let parts = ((match (contract).result with
| Typed (shape, text, line) -> ((Rlist.of_list [ (guard ((Kava_types.check_of (shape) ("result"))) (({ file = file; what = ("type result: " ^ (text)); line = line } : failure))) ]))
| Void -> (Rlist.empty)
| Untyped -> (Rlist.empty))) in
let parts = Rlist.fold_left (fun parts clause ->
begin
let parts = 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 247) *)
(Rlist.append (parts) ((guard ((clause : clause).code) (({ file = file; what = ("ensures " ^ ((clause).text)); line = (clause : clause).line } : failure))))) in
parts
end) parts ((contract).ensured) in
let parts = Rlist.fold_left (fun parts clause ->
begin
let parts = 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 259) *)
(Rlist.append (parts) ((guard ((clause : clause).code) (({ file = file; what = ("invariant " ^ ((clause).text)); line = (clause : clause).line } : failure))))) in
parts
end) parts ((contract).invariants) in
(Rstr.join_with (parts) (" "))
end
