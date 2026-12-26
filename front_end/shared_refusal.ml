type t = Accessors | Generators | Computed_names | Private_names | Colon_expected | New | Exceptions | Hold_on_pattern of string | Owned_declares_name | Owned_declares_one | Assigned_handover | Handed_argument_name | Inout_argument_name | Alias_in_block of string | Alias_unended of string | Classes | Loop_costs_one | Function_costs_one

let refusal_text (refusal : t) =
  match refusal with
  | Accessors -> "unsupported: getters, setters and async methods"
  | Generators -> "unsupported: generators"
  | Computed_names -> "unsupported: computed property names"
  | Private_names -> "unsupported: private names"
  | Colon_expected -> "expected `:` after a property's name"
  | New -> "unsupported: `new`: kava makes no object with `new`: write a record or an array literal, or `range(n)` for n items; Maps, Sets and Errors are not in kava yet"
  | Exceptions -> "unsupported: exceptions (`try`, `catch` and `throw`): kava has none yet: return a result the caller tests, such as `{ ok: false, why: \"...\" }`"
  | Hold_on_pattern word -> "`" ^ word ^ "` goes before a parameter's name, not a pattern"
  | Owned_declares_name -> "`own let` and `own const` declare a name: write `own let <name> = ...`"
  | Owned_declares_one -> "`own let` and `own const` declare one name"
  | Assigned_handover -> "`own` after `=` hands over a variable: write `= own <name>`"
  | Handed_argument_name -> "`own` hands over a variable: write `own <name>`"
  | Inout_argument_name -> "`inout` lends a variable for change: write `inout <name>`"
  | Alias_in_block name -> "type: an alias stands at the top level: move `type " ^ name ^ "` out of its block"
  | Alias_unended name -> "expected `;` to end the alias `" ^ name ^ "`: write `type " ^ name ^ " = <type>;`"
  | Classes -> "unsupported: classes: Kava has no classes: use a record type and functions that take it"
  | Loop_costs_one -> "a loop takes one `cost` clause"
  | Function_costs_one -> "a function takes one `cost` clause"
