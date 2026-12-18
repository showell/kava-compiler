val read : file:string -> string -> (Reader_facts.t, Refusal.t) result

exception Crashed of string
