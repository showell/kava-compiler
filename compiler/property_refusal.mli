(* The refusals an object literal's property and a class's method share
   (property_refusal.ml). *)

type t = Accessors | Generators | Computed_names | Private_names | Colon_expected

(* The refusal's fault text. *)
val refusal_text : t -> string
