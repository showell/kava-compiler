type t = Accessors | Generators | Computed_names | Private_names | Colon_expected | New_type_arguments | Alias_in_block of string | Alias_unended of string | Classes

let refusal_text (refusal : t) =
  match refusal with
  | Accessors -> "unsupported: getters, setters and async methods"
  | Generators -> "unsupported: generators"
  | Computed_names -> "unsupported: computed property names"
  | Private_names -> "unsupported: private names"
  | Colon_expected -> "expected `:` after a property's name"
  | New_type_arguments -> "a type argument on `new` is kava's, read in a .kava file; JavaScript reads `new Set<i64>(xs)` as the comparisons `(new Set < i64) > (xs)`"
  | Alias_in_block name -> "type: an alias stands at the top level: move `type " ^ name ^ "` out of its block"
  | Alias_unended name -> "expected `;` to end the alias `" ^ name ^ "`: write `type " ^ name ^ " = <type>;`"
  | Classes -> "unsupported: classes: Kava has no classes: use a record type and functions that take it, as `benchmark_kava_programs/bank.kava` does"
