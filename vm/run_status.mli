(* How a run stands: running, finished, faulted (the VM refuses; the first
   fault wins) or thrown (a JavaScript throw in flight). One type for the
   machine and the value rules alike. Read it by pattern; make one only
   through the transitions below, each of which keeps its rule. *)

open Roc

(* Where a throw in flight was thrown, as the VM keeps it at run time: the
   line and column its message reports and a finally holds on the stack
   (Machine.caught). It is never a source position: it has no offset and no
   origin, since a finally's slots hold the line and column alone. *)
type throw_place = { line : int; column : int }

(* The throw place of a source position: its line and column. *)
val throw_place : Lexer.source_position -> throw_place

type throw = { value : Heap.value; place : throw_place }

type t = private
  | Running
  | Finished (* main returned at depth 0, or Finish ran *)
  | Faulted of Rstr.t
  | Thrown of throw

val running : t

val is_running : t -> bool

val faulted : t -> Rstr.t -> t
(* Only from Running; any other status is kept (the first fault wins). *)

val thrown : t -> throw -> t
(* Only from Running; any other status is kept. *)

val finished : t -> t
(* Only from Running; any other status is kept. *)

val caught : t -> t
(* Thrown to Running; crashes on any other status. *)

val resumed_for_events : t -> t
(* Finished to Running, for a canvas program's events; any other status
   is kept. *)

(* What the VM refuses to run: the "unsupported: ..." text, to which the
   place that faults adds the line's note. *)
type refusal = Unsupported of Rstr.t

(* A refusal, raised where it is found and caught where a result is given. *)
exception Refused of refusal

val or_refused : ('a, refusal) result -> 'a
(* A result's value, or its refusal raised. *)
