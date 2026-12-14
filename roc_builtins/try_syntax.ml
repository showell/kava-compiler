(* Roc's `?` in OCaml: `let* x = e in rest` is rest with the value of e's
   Ok, or e's Err as the function's result (Result.bind). Generated code
   opens this module where it uses `?`. *)

let ( let* ) = Result.bind
