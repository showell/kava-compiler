(* The static rules on the reader's facts and the bindings together. Roc
   oracle: KavaRules.handovers_held. *)

open Reader_facts

let position (reader : Reader_facts.t) index = (Tokens.get reader.tokens index).position

(* The binding the name the reader met at [index] stands for, if any. *)
let met_binding (reader : Reader_facts.t) (facts : Bindings_facts.t) index = Bindings_facts.name_binding facts.names (position reader index).offset

let handovers_held (reader : Reader_facts.t) (facts : Bindings_facts.t) =
  let constants = Hashtbl.create 16 in
  List.iter (fun index -> match met_binding reader facts index with Some binding -> Hashtbl.replace constants binding () | None -> ()) reader.constants;
  let is_constant (met : use) : bool =
    met.role = Handed && match met_binding reader facts met.index with Some binding -> Hashtbl.mem constants binding | None -> false
  in
  match List.find_opt is_constant reader.uses with
  | None -> Ok ()
  | Some met ->
    Error
      { Refusal.rule = Handovers; position = position reader met.index;
        why =
          Printf.sprintf "`own` hands over a variable it can then poison, and `%s` is a `const`: declare it `own let %s`, or pass it without `own`" met.name
            met.name }

