(* Refusals several parse sites share, and their texts; shared_refusal.ml
   says which sites use each. *)

type t = Accessors | Generators | Computed_names | Private_names | Colon_expected | New_type_arguments

(* The refusal's fault text. *)
val refusal_text : t -> string
