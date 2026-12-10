(* A place in a Roc file, as both tools give it: lines and columns count
   from 1, columns in bytes, and [stop] is one past the last byte. *)

type position = { line : int; column : int }

type t = { start : position; stop : position }

(* A tool writes 0 in all four fields for a node with no place of its own. *)
let of_fields ~line ~column ~end_line ~end_column =
  if line = 0 && column = 0 && end_line = 0 && end_column = 0 then None
  else Some { start = { line; column }; stop = { line = end_line; column = end_column } }

let to_string span =
  Printf.sprintf "%d.%d-%d.%d" span.start.line span.start.column span.stop.line span.stop.column
