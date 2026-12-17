(* A refusal's kind: refusal_kinds.mli says what it is. *)

type kind = Fact_left_out | Unbuilt | Wrong

let said kind why =
  let words = match kind with Fact_left_out -> "fact left out" | Unbuilt -> "not built yet" | Wrong -> "wrong" in
  words ^ ": " ^ why
