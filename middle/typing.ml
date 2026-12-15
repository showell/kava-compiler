(* Typing's step. Roc oracle: KavaTyping.found_in. *)

type proved = { typing : Typing_facts.t; traps : Trap.t list }

exception Walk_awaited of string

let refusal why position : Refusal.t = { rule = Typing; why; position }

(* A name the program binds that is one of kava's conversions'. *)
let reserved_name_refusal (reader : Reader_facts.t) =
  List.find_map
    (fun (met : Reader_facts.use) ->
      if met.role = Bound && List.mem met.name Typing_shapes.reserved_names then
        Some (refusal (Typing_texts.reserved_name_refusal met.name) (Tokens.get reader.tokens met.index).position)
      else None)
    reader.uses

(* The first `**` or `**=` of a program the type rules don't judge. *)
let unjudged_power_refusal (reader : Reader_facts.t) =
  let rec first (index : Tokens.index) =
    if (index :> int) >= Tokens.count reader.tokens then None
    else
      let token = Tokens.get reader.tokens index in
      match token.kind with Punct ("**" | "**=") -> Some (refusal Typing_texts.unjudged_power_refusal token.position) | _ -> first (Tokens.next index)
  in
  first Tokens.first

let nothing_proved = { typing = Typing_facts.nothing_proved; traps = [] }

let proved_program (reader : Reader_facts.t) (resolved : Resolve.resolved_program) ~written_methods =
  ignore written_methods;
  match reserved_name_refusal reader with
  | Some refused -> Error refused
  | None when not (Judged.is_judged reader) -> ( match unjudged_power_refusal reader with Some refused -> Error refused | None -> Ok nothing_proved)
  | None -> (
    match Class_checks.checked_classes reader resolved with
    | Error refused -> Error refused
    | Ok _classes -> raise (Walk_awaited "the walk"))
