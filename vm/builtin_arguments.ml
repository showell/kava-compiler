(* The arguments a builtin was called with (builtin_arguments.mli). *)

open Roc

type t = Heap.value Rlist.t

let of_values (values : Heap.value Rlist.t) : t = values

let count (arguments : t) : int = Rlist.len arguments

let is_given (arguments : t) (position : int) : bool = position < Rlist.len arguments

let at (arguments : t) (position : int) : Heap.value =
  match Rlist.get arguments position with Ok value -> value | Error _ -> Heap.Undefined

let is_absent (arguments : t) (position : int) : bool =
  match at arguments position with Heap.Undefined -> true | _ -> false

let number_at (arguments : t) (position : int) : float option =
  match at arguments position with Heap.Number number -> Some number | _ -> None

let text_at (arguments : t) (position : int) : Text_value.t option =
  match at arguments position with Heap.Text text -> Some text | _ -> None

let values_from (arguments : t) (position : int) : Heap.value Rlist.t = Rlist.drop_first arguments position

let to_values (arguments : t) : Heap.value Rlist.t = arguments
