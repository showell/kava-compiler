open Roc

type throw_place = { line : int; column : int }

let throw_place (position : Lexer.source_position) : throw_place = { line = position.line; column = position.column }

type throw = { value : Heap.value; place : throw_place }

type t = Running | Finished | Faulted of Rstr.t | Thrown of throw

let running : t = Running

let is_running (status : t) : bool =
  match status with Running -> true | Finished | Faulted _ | Thrown _ -> false

let faulted (status : t) (why : Rstr.t) : t =
  match status with Running -> Faulted why | Finished | Faulted _ | Thrown _ -> status

let thrown (status : t) (throw : throw) : t =
  match status with Running -> Thrown throw | Finished | Faulted _ | Thrown _ -> status

let finished (status : t) : t =
  match status with Running -> Finished | Finished | Faulted _ | Thrown _ -> status

let caught (status : t) : t =
  match status with
  | Thrown _ -> Running
  | Running | Finished | Faulted _ -> Crash.crash "Run_status.caught: a handler catches only a throw in flight"

let resumed_for_events (status : t) : t =
  match status with Finished -> Running | Running | Faulted _ | Thrown _ -> status

type refusal = Unsupported of Rstr.t

exception Refused of refusal

let or_refused = function Ok value -> value | Error refusal -> raise (Refused refusal)
