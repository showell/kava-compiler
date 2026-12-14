(* The list functions the middle calls on a list as long as the program
   (its tokens, uses, edits, facts), each walked without the stack: OCaml
   4.14's List.map, mapi, concat_map and (@) recurse once per item, and a
   long program overflows the stack under them. Each keeps the order its
   List namesake gives. *)

val map : ('a -> 'b) -> 'a list -> 'b list
val mapi : (int -> 'a -> 'b) -> 'a list -> 'b list
val concat_map : ('a -> 'b list) -> 'a list -> 'b list

(* [first] then [second]. *)
val append : 'a list -> 'a list -> 'a list
