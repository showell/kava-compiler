(* Generated from kava/roc/KavaOwnershipPaths.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc
open Try_syntax

type next_flow_result = 
(* port-suspect 2 anonymous-union-type: named for the union next_flow takes as result (Roc line 89) *)
Reached of Kava_ownership_types.flow | Unreached

type tracked_of_error = 
(* port-suspect 2 anonymous-union-type: named for the union tracked_of takes as error (Roc line 105) *)
Not_found

type spend_argument = 
(* port-suspect 2 anonymous-record-type: named for the record spend takes as argument (Roc line 118) *)
{ tracked : Kava_ownership_types.tracked; line : int }

type loop_out_argument = 
(* port-suspect 2 anonymous-record-type: named for the record loop_out takes as argument (Roc line 175) *)
{ entry_flow : Kava_ownership_types.flow; labels : int Rlist.t; pass : (Kava_ownership_types.flow -> (Kava_ownership_types.pass, Lexer.fault) result) }

type caught_path_argument = 
(* port-suspect 2 anonymous-record-type: named for the record caught_path takes as argument (Roc line 232) *)
{ tried : Kava_ownership_types.out; flow : Kava_ownership_types.flow }

let status_join (one : Kava_ownership_types.status) (other : Kava_ownership_types.status) : Kava_ownership_types.status =
(match (one, other) with
| (Kava_ownership_types.Live, Kava_ownership_types.Live) -> (Kava_ownership_types.Live)
| (Kava_ownership_types.Spent (line), Kava_ownership_types.Spent (_)) -> (Kava_ownership_types.Spent (line))
| (Kava_ownership_types.Maybe_spent (line), _) -> (Kava_ownership_types.Maybe_spent (line))
| (_, Kava_ownership_types.Maybe_spent (line)) -> (Kava_ownership_types.Maybe_spent (line))
| (Kava_ownership_types.Spent (line), Kava_ownership_types.Live) -> (Kava_ownership_types.Maybe_spent (line))
| (Kava_ownership_types.Live, Kava_ownership_types.Spent (line)) -> (Kava_ownership_types.Maybe_spent (line)))

let join (one : Kava_ownership_types.path) (other : Kava_ownership_types.path) : Kava_ownership_types.path =
begin
let variables = ref (Rlist.empty) in
Rlist.iter (one) (fun mine ->
begin
let status = (match (Rlist.find_first (other) ((fun theirs ->
(((theirs : Kava_ownership_types.tracked).variable) = ((mine : Kava_ownership_types.tracked).variable))))) with
| Ok (theirs) -> ((status_join ((mine : Kava_ownership_types.tracked).status) ((theirs : Kava_ownership_types.tracked).status)))
| Error (No_match) -> ((status_join ((mine : Kava_ownership_types.tracked).status) (Kava_ownership_types.Live)))) in
variables := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 29) *)
(Rlist.append (!variables) (({ (mine) with status = status } : Kava_ownership_types.tracked)));
()
end);
Rlist.iter (other) (fun theirs ->
begin
(if (not ((Rlist.any (one) ((fun mine ->
(((mine : Kava_ownership_types.tracked).variable) = ((theirs : Kava_ownership_types.tracked).variable))))))) then (begin
let status = (status_join (Kava_ownership_types.Live) ((theirs : Kava_ownership_types.tracked).status)) in
variables := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 34) *)
(Rlist.append (!variables) (({ (theirs) with status = status } : Kava_ownership_types.tracked)));
()
end))
end);
!variables
end

let join_all (first : Kava_ownership_types.path) (others : Kava_ownership_types.path Rlist.t) : Kava_ownership_types.path =
begin
let path = (first) in
let path = Rlist.fold_left (fun path other ->
begin
let path = (join (path) (other)) in
path
end) path (others) in
path
end

let join_falls (paths : Kava_ownership_types.path Rlist.t) : Kava_ownership_types.out_falls =
(match (Rlist.first (paths)) with
| Ok (first) -> (Some ((join_all (first) ((Rlist.drop_first (paths) (1))))))
| Error (List_was_empty) -> (None))

let is_same (one : Kava_ownership_types.path) (other : Kava_ownership_types.path) : bool =
begin
let is_in_other = (fun mine ->
(Rlist.any (other) ((fun theirs ->
(((((theirs : Kava_ownership_types.tracked).variable) = ((mine : Kava_ownership_types.tracked).variable))) && ((((theirs : Kava_ownership_types.tracked).status) = ((mine : Kava_ownership_types.tracked).status)))))))) in
(((U64.is_eq ((Rlist.len (one))) ((Rlist.len (other))))) && ((Rlist.all (one) (is_in_other))))
end

let prune (path : Kava_ownership_types.path) (serial : int) : Kava_ownership_types.path =
(Rlist.drop_if (path) ((fun tracked ->
(U64.is_eq (((tracked : Kava_ownership_types.tracked).variable : Kava_ownership_types.variable).scope) (serial)))))

let prune_out (out : Kava_ownership_types.out) (serial : int) : Kava_ownership_types.out =
({ falls = (match (out : Kava_ownership_types.out).falls with
| Some (path) -> (Some ((prune (path) (serial))))
| None -> (None)); jumps = (Rlist.map ((out : Kava_ownership_types.out).jumps) ((fun jump ->
({ (jump) with path = (prune ((jump : Kava_ownership_types.jump).path) (serial)) } : Kava_ownership_types.jump)))); gathered = (out : Kava_ownership_types.out).gathered } : Kava_ownership_types.out)

let falling (flow : Kava_ownership_types.flow) : Kava_ownership_types.out =
({ falls = Some ((flow : Kava_ownership_types.flow).path); jumps = Rlist.empty; gathered = (flow : Kava_ownership_types.flow).gathered } : Kava_ownership_types.out)

let next_flow (out : Kava_ownership_types.out) (walk : Kava_ownership_types.walk) : next_flow_result =
(match (out : Kava_ownership_types.out).falls with
| Some (path) -> ((Reached { path = path; gathered = (out : Kava_ownership_types.out).gathered; walk = walk }))
| None -> (Unreached))

let tracked_of (path : Kava_ownership_types.path) (variable : Kava_ownership_types.variable) : (Kava_ownership_types.tracked, tracked_of_error) result =
(Result.map_error (fun _ -> Not_found) ((Rlist.find_first (path) ((fun tracked ->
(((tracked : Kava_ownership_types.tracked).variable) = (variable)))))))

let with_tracked (path : Kava_ownership_types.path) (tracked : Kava_ownership_types.tracked) : Kava_ownership_types.path =
(Rlist.append ((Rlist.drop_if (path) ((fun other ->
(((other : Kava_ownership_types.tracked).variable) = ((tracked : Kava_ownership_types.tracked).variable)))))) (tracked))

let spend (flow : Kava_ownership_types.flow) ~tracked:(tracked) ~line:(line) : Kava_ownership_types.flow =
begin
let spent = ({ (tracked) with status = Kava_ownership_types.Spent (line) } : Kava_ownership_types.tracked) in
let gathered = (flow : Kava_ownership_types.flow).gathered in
({ (flow) with path = (with_tracked ((flow : Kava_ownership_types.flow).path) (spent)); gathered = ({ (gathered) with spent = (Rlist.append ((gathered : Kava_ownership_types.gathered).spent) (spent)) } : Kava_ownership_types.gathered) } : Kava_ownership_types.flow)
end

let renew (path : Kava_ownership_types.path) (variable : Kava_ownership_types.variable) : Kava_ownership_types.path =
(match (tracked_of (path) (variable)) with
| Ok (tracked) -> ((with_tracked (path) (({ (tracked) with status = Kava_ownership_types.Live } : Kava_ownership_types.tracked))))
| Error (Not_found) -> (path))

let with_path (flow : Kava_ownership_types.flow) (path : Kava_ownership_types.path) : Kava_ownership_types.flow =
({ (flow) with path = path } : Kava_ownership_types.flow)

let either (one : Kava_ownership_types.flow) (other : Kava_ownership_types.flow) : Kava_ownership_types.flow =
({ (other) with path = (join ((one : Kava_ownership_types.flow).path) ((other : Kava_ownership_types.flow).path)) } : Kava_ownership_types.flow)

let falls_paths (out : Kava_ownership_types.out) : Kava_ownership_types.path Rlist.t =
(match (out : Kava_ownership_types.out).falls with
| Some (path) -> ((Rlist.of_list [ path ]))
| None -> (Rlist.empty))

let is_loop_jump (labels : int Rlist.t) (jump : Kava_ownership_types.jump) : bool =
(match (jump : Kava_ownership_types.jump).label with
| Roc_shaped_ast.Unlabelled -> (true)
| Roc_shaped_ast.Named (label) -> ((Rlist.contains ~eq:U64.is_eq (labels) (label))))

let continue_paths (labels : int Rlist.t) (jumps : Kava_ownership_types.jump Rlist.t) : Kava_ownership_types.path Rlist.t =
begin
let is_mine = (fun jump ->
(((((jump : Kava_ownership_types.jump).kind) = (Kava_ownership_types.Continues))) && ((is_loop_jump (labels) (jump))))) in
(Rlist.map ((Rlist.keep_if (jumps) (is_mine))) ((fun jump ->
(jump : Kava_ownership_types.jump).path)))
end

let jumps_kept (labels : int Rlist.t) (jumps : Kava_ownership_types.jump Rlist.t) : Kava_ownership_types.jump Rlist.t =
begin
let is_mine = (fun jump ->
(((((jump : Kava_ownership_types.jump).kind) = (Kava_ownership_types.Continues))) && ((is_loop_jump (labels) (jump))))) in
(Rlist.drop_if (jumps) (is_mine))
end

(* port-suspect 4 long-function: 49 lines (Roc line 180) *)
let loop_out ~entry_flow:(entry_flow) ~labels:(labels) ~pass:(pass) : (Kava_ownership_types.out, Lexer.fault) result =
begin
let entry = entry_flow in
let head = ((entry : Kava_ownership_types.flow).path) in
let gathered = ((entry : Kava_ownership_types.flow).gathered) in
let rounds = (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 184) *)
0) in
let moves_before = (Rlist.len (((entry : Kava_ownership_types.flow).gathered : Kava_ownership_types.gathered).moves)) in
let takes_before = (Rlist.len (((entry : Kava_ownership_types.flow).gathered : Kava_ownership_types.gathered).takes)) in
let take_calls_before = (Rlist.len (((entry : Kava_ownership_types.flow).gathered : Kava_ownership_types.gathered).take_calls)) in
let rec loop_1 gathered head rounds =
(if (I64.is_lt (rounds) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 192) *)
16)) then (begin

(* port-suspect 1 bare-preposition-name: from is a preposition alone (Roc line 193) *)
let from = gathered in
let restarted = (let evaluated_2 = (Rlist.take_first ((from : Kava_ownership_types.gathered).moves) (moves_before)) in
let evaluated_3 = (Rlist.take_first ((from : Kava_ownership_types.gathered).takes) (takes_before)) in
let evaluated_4 = (Rlist.take_first ((from : Kava_ownership_types.gathered).take_calls) (take_calls_before)) in
({ (from) with moves = evaluated_2; takes = evaluated_3; take_calls = evaluated_4 } : Kava_ownership_types.gathered)) in
let* tried_1 = (pass (({ (entry) with path = head; gathered = restarted } : Kava_ownership_types.flow))) in
let walked = tried_1 in
let gathered = ((walked : Kava_ownership_types.pass).out : Kava_ownership_types.out).gathered in
let continues = (continue_paths (labels) (((walked : Kava_ownership_types.pass).out : Kava_ownership_types.out).jumps)) in
let next = (join_all ((entry : Kava_ownership_types.flow).path) ((Rlist.concat ((walked : Kava_ownership_types.pass).back_paths) (continues)))) in
(if (is_same (next) (head)) then (begin
let is_break = (fun jump ->
(((((jump : Kava_ownership_types.jump).kind) = (Kava_ownership_types.Breaks))) && ((is_loop_jump (labels) (jump))))) in
let breaks = (Rlist.map ((Rlist.keep_if (((walked : Kava_ownership_types.pass).out : Kava_ownership_types.out).jumps) (is_break))) ((fun jump ->
(jump : Kava_ownership_types.jump).path))) in
let outer = (Rlist.drop_if (((walked : Kava_ownership_types.pass).out : Kava_ownership_types.out).jumps) ((fun jump ->
(is_loop_jump (labels) (jump))))) in
let leaving = (Rlist.concat ((walked : Kava_ownership_types.pass).leaving_paths) (breaks)) in
Ok (({ falls = (join_falls (leaving)); jumps = outer; gathered = gathered } : Kava_ownership_types.out))
end)
else (let head = next in
let rounds = (I64.plus (rounds) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 224) *)
1)) in
(loop_1 (gathered) (head) (rounds))))
end)
else (let rises = "KavaOwnershipPaths.loop_out: a head settles, as a state only rises" in
(Crash.crash rises)))
in
loop_1 gathered head rounds
end

let caught_path ~tried:(tried) ~flow:(flow) : Kava_ownership_types.path =
begin
let ways_out = (Rlist.concat ((falls_paths (tried))) ((Rlist.map ((tried : Kava_ownership_types.out).jumps) ((fun jump ->
(jump : Kava_ownership_types.jump).path))))) in
let path = ref ((join_all ((flow : Kava_ownership_types.flow).path) (ways_out))) in
Rlist.iter ((Rlist.drop_first (((tried : Kava_ownership_types.out).gathered : Kava_ownership_types.gathered).spent) ((Rlist.len (((flow : Kava_ownership_types.flow).gathered : Kava_ownership_types.gathered).spent))))) (fun spent ->
begin
let line = (match (spent : Kava_ownership_types.tracked).status with
| Kava_ownership_types.Spent (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 241) *)
at) -> (at)
| Kava_ownership_types.Maybe_spent (
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 242) *)
at) -> (at)
| Kava_ownership_types.Live -> ((Crash.crash "KavaOwnershipPaths.caught_path: a variable spent is spent"))) in
(if (Rlist.contains ~eq:U64.is_eq (((flow : Kava_ownership_types.flow).walk : Kava_ownership_types.walk).scopes) (((spent : Kava_ownership_types.tracked).variable : Kava_ownership_types.variable).scope)) then (begin
path := (with_tracked (!path) (({ (spent) with status = Kava_ownership_types.Maybe_spent (line) } : Kava_ownership_types.tracked)));
()
end))
end);
!path
end
