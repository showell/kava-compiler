type t = Accessors | Generators | Computed_names | Private_names | Colon_expected | New_type_arguments

let refusal_text (refusal : t) =
  match refusal with
  | Accessors -> "unsupported: getters, setters and async methods"
  | Generators -> "unsupported: generators"
  | Computed_names -> "unsupported: computed property names"
  | Private_names -> "unsupported: private names"
  | Colon_expected -> "expected `:` after a property's name"
  | New_type_arguments -> "a type argument on `new` is kava's, read in a .kava file; JavaScript reads `new Set<i64>(xs)` as the comparisons `(new Set < i64) > (xs)`"
