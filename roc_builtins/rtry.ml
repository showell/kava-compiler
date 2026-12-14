(* Roc's Try methods, on OCaml's result (docs/builtins.md). *)

(* The Err's value mapped by [f]; an Ok as it is. *)
let map_err (t : ('a, 'e) result) (f : 'e -> 'f) : ('a, 'f) result = match t with Ok v -> Ok v | Error e -> Error (f e)

(* Whether it is an Ok. *)
let is_ok (t : ('a, 'e) result) = match t with Ok _ -> true | Error _ -> false
