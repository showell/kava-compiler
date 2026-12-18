type receiver_kind = Of_arrays | Of_texts | Unknown

type t

val table : Bindings_facts.t -> t

val receiver_kind : t -> Bindings_facts.receiver -> receiver_kind
