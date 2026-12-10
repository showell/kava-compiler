(* The refusals an object literal's property and a class's method share,
   and their texts: one home, so Parser_basics (object literals) and
   Class_desugaring (classes) both read it and neither imports the other
   for it. *)

type t = Accessors | Generators | Computed_names | Private_names | Colon_expected

let refusal_text (refusal : t) =
  match refusal with
  | Accessors -> "unsupported: getters, setters and async methods"
  | Generators -> "unsupported: generators"
  | Computed_names -> "unsupported: computed property names"
  | Private_names -> "unsupported: private names"
  | Colon_expected -> "expected `:` after a property's name"
