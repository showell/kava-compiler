type refusal = { what : string; position : Source_position.t option }

exception Refused of refusal

let refuse ?at what = raise (Refused { what; position = at })
