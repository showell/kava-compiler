(* Refusals that several parse sites share, and their texts, in one home
   that Parser_basics and Class_desugaring both read without importing
   each other:
   - Accessors: an object literal's property and a class's method;
   - Generators: those two, and a `function*`;
   - Computed_names: a computed key in an object literal or pattern (a
     class's computed method name has its own text, Class_desugaring's);
   - Private_names: `#` starting an expression or after `.` (a class's
     `#` member has its own text);
   - Colon_expected: an object literal's or pattern's property;
   - New_type_arguments: a `<` right after `new Name` the parser meets:
     only in plain JavaScript, since kava's reader reads first and cuts a
     Map's or a Set's type argument (Reader_annotations.made_type).
   The module's name says less than this (not every site is a property);
   it is held for the owner. *)

type t = Accessors | Generators | Computed_names | Private_names | Colon_expected | New_type_arguments

let refusal_text (refusal : t) =
  match refusal with
  | Accessors -> "unsupported: getters, setters and async methods"
  | Generators -> "unsupported: generators"
  | Computed_names -> "unsupported: computed property names"
  | Private_names -> "unsupported: private names"
  | Colon_expected -> "expected `:` after a property's name"
  | New_type_arguments -> "a type argument on `new` is kava's, read in a .kava file; JavaScript reads `new Set<i64>(xs)` as the comparisons `(new Set < i64) > (xs)`"
