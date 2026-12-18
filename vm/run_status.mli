open Roc

type throw_place = { line : int; column : int }

val throw_place : Lexer.source_position -> throw_place

type throw = { value : Heap.value; place : throw_place }

type t = private
  | Running
  | Finished
  | Faulted of Rstr.t
  | Thrown of throw

val running : t

val is_running : t -> bool

val faulted : t -> Rstr.t -> t

val thrown : t -> throw -> t

val finished : t -> t

val caught : t -> t

val resumed_for_events : t -> t

type refusal = Unsupported of Rstr.t

exception Refused of refusal

val or_refused : ('a, refusal) result -> 'a
