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
