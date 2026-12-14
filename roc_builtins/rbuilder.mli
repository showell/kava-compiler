(* A Str built up by appending (roc_builtins/rbuilder.ml): what the transpiler
   writes for a Str field only ever appended to and read at the end
   (the deleted transpiler's string_builders.ml, in git history at f490236, docs/builtins.md). A value, as a Str is:
   [append] leaves the builder it was given reading as it did.

   The type is abstract, and polymorphic comparison is not allowed on it
   (=, <>, compare, Hashtbl.hash): two builders with the same text may share
   one buffer or not, so a structural answer would be wrong without a word.
   [=] and [compare] raise Invalid_argument on it; compare texts with
   [contents]. *)

type t

val of_string : Rstr.t -> t
val append : t -> Rstr.t -> t
val contents : t -> Rstr.t
