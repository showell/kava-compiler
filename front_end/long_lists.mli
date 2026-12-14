(* The list functions the compiler calls on a list as long as the program
   (its statements, an array literal's items, the middle's tokens, uses,
   edits and facts), each walked without the stack: OCaml 4.14's List.map,
   mapi, combine and (@) recurse once per item, and a long program
   overflows the stack under them. Each keeps the order its List namesake
   gives. The one home for them: the front end, the middle, the VM, the
   checks and the commands call these, and scripts/stack_safe_lint.shale refuses the List forms
   outside the sites it allows by name. *)

val map : ('a -> 'b) -> 'a list -> 'b list
val mapi : (int -> 'a -> 'b) -> 'a list -> 'b list
val concat_map : ('a -> 'b list) -> 'a list -> 'b list

(* [first] then [second]. *)
val append : 'a list -> 'a list -> 'a list

(* The pairs of two lists of one length; invalid_arg on two lengths, as
   List.combine. *)
val combine : 'a list -> 'b list -> ('a * 'b) list
