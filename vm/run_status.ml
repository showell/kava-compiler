(* How a run stands: running, finished, faulted (the VM refuses; the first
   fault wins) or thrown (a JavaScript throw in flight). One type for the
   machine and the value rules alike. *)

open Roc

type throw = { value : Heap.value; site : Lexer.source_position }

type t = Running | Finished | Faulted of Rstr.t | Thrown of throw

let running : t = Running

let is_running (status : t) : bool =
  match status with Running -> true | Finished | Faulted _ | Thrown _ -> false

(* Only from Running; any other status is kept (the first fault wins). *)
let faulted (status : t) (why : Rstr.t) : t =
  match status with Running -> Faulted why | Finished | Faulted _ | Thrown _ -> status

(* What the VM refuses to run: the "unsupported: ..." text, to which the
   place that faults adds the line's note. *)
type refusal = Unsupported of Rstr.t

(* A refusal, raised where it is found and caught where a result is given. *)
exception Refused of refusal

(* A result's value, or its refusal raised. *)
let or_refused = function Ok value -> value | Error refusal -> raise (Refused refusal)
