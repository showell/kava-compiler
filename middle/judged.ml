(* Whether the type rules judge a program. Roc oracle: KavaTyping.is_judged. *)

let is_judged (reader : Reader_facts.t) : bool =
  let is_conversion (met : Reader_facts.use) : bool = List.mem met.name Typing_shapes.reserved_names in
  reader.typed_names <> [] || reader.typed_makes <> [] || reader.signatures <> [] || reader.typed_fields <> [] || List.exists is_conversion reader.uses
