type t = Accessors | Generators | Computed_names | Private_names | Colon_expected | New | Exceptions | Hold_on_pattern of string | Owned_declares_name | Owned_declares_one | Assigned_handover | Handed_argument_name | Inout_argument_name | Alias_in_block of string | Alias_unended of string | Classes | Loop_costs_one | Function_costs_one

val refusal_text : t -> string
