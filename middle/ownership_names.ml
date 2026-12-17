(* The ownership rules on a name: ownership_names.mli says what each part
   is. Roc oracle: KavaOwnershipNames. *)

open Ownership_paths

type handling = Kept | Lent | Moved of Ownership_facts.into | Handed of Ownership_facts.into | Lent_for_change | Test

exception Refused of Refusal.t

let refuse (at : Lexer.source_position) why = raise (Refused { rule = Ownership; why; position = at })

let variable (slot : Ast.slot) = match slot with Local { binding; _ } -> Some binding | Unresolved | Global _ | Undeclared -> None

let argument_hold walk (at : Lexer.source_position) = Ownership_facts.argument_hold_at (facts walk) at.offset

let spent_why name status =
  match status with
  | Live -> None
  | Spent line -> Some (Printf.sprintf "`%s` is spent: it was handed over at line %d" name line)
  | Maybe_spent line -> Some (Printf.sprintf "`%s` may be spent here: it was handed over at line %d on a way that reaches here" name line)

let item_kept name container =
  Printf.sprintf "`%s` is an item lent by `%s`, and this use would keep it: use it in place, or take it out of `%s` (`%s.take(...)`)" name container
    container container

let name_used ~name ~slot ~(at : Lexer.source_position) ~handling (flow : flow) : flow =
  let walk = flow.walk in
  let named = "`" ^ name ^ "`" in
  let refused why = refuse at why in
  match variable slot with
  | None -> flow
  | Some binding when (match handling with Moved _ | Handed _ -> is_top_variable walk binding | _ -> false) && open_top_function walk <> None ->
    (* A global loan's variable handed over in a top-level function: noted,
       and refused after the walk, whatever the order of the lines. *)
    let is_returned : bool = match handling with Moved Returned | Handed Returned -> true | _ -> false in
    handed_in_top_function walk at ~name ~function_name:(Option.get (open_top_function walk)) ~is_returned;
    flow
  | Some binding -> (
    match tracked flow.path binding with
    | None ->
      if (match handling with Handed _ -> true | _ -> false) then
        spend flow { binding; name; mode = Plain; status = Live; owner = walk.function_scope; shape = None } ~line:at.line
      else flow
    | Some held ->
      let is_outer : bool = held.owner <> walk.function_scope in
      (if not is_outer then match spent_why name held.status with Some why -> refused why | None -> ());
      let shares = Printf.sprintf "%s is owned, and this use would share it: hand it over (`own %s`) or lend it (`lent %s`)" named name name in
      let lent_change = named ^ " is lent for change (`inout`)" in
      let loan_refused = "a closure can't take a loan" in
      let closure_hands = named ^ " belongs to the closure that took it, which may run again: it can't be handed over there" in
      match (held.mode, handling) with
      | Plain, Handed _ when not is_outer -> spend flow held ~line:at.line
      | Plain, _ -> flow
      | In_out, _ when is_outer -> refused (lent_change ^ ", and " ^ loan_refused)
      | Lent_parameter, _ when is_outer -> refused (named ^ " is lent, and " ^ loan_refused)
      | In_out, (Moved _ | Handed _) -> refused (lent_change ^ ": it can't be handed over")
      | In_out, Kept -> refused (lent_change ^ ", and this use would share it")
      | In_out, _ -> flow
      | Lent_parameter, (Moved _ | Handed _) -> refused (named ^ " is lent: it can't be handed over")
      | Lent_parameter, Lent_for_change -> refused (named ^ " is lent: it can't be lent for change")
      | Lent_parameter, Kept -> refused (named ^ " is lent, and this use would keep it")
      | Lent_parameter, _ -> flow
      | Part container, _ when is_outer -> refused (Printf.sprintf "%s is an item lent by `%s`, and %s" named container.name loan_refused)
      | Part container, (Kept | Moved _ | Handed _) -> refused (item_kept name container.name)
      | Part _, _ -> flow
      | _, Kept -> refused shares
      | _, (Moved _ | Handed _) when is_outer -> refused closure_hands
      | _, _ when is_outer ->
        capture walk binding;
        flow
      | _, Moved into ->
        let spent = spend flow held ~line:at.line in
        add_move walk at;
        add_handover walk held ~at into;
        spent
      | _, Handed into ->
        add_handover walk held ~at into;
        spend flow held ~line:at.line
      | _, _ -> flow)

let name_assigned ~name ~slot ~at (flow : flow) : flow =
  match variable slot with
  | None -> flow
  | Some binding -> (
    let named = "`" ^ name ^ "`" in
    match tracked flow.path binding with
    | Some { mode = Owned_const; _ } -> refuse at (named ^ " is an owned `const`: it can't be given a new value")
    (* A scalar, a union or a string can't change in place, so `inout` on
       one is wrong whatever the body does: typing refuses it with its one
       message (Typing_hold_words, part C), which names the fix. Ownership
       says nothing here, so that message speaks. *)
    | Some { mode = In_out; shape; _ } when Ownership_facts.is_unchanging shape -> { flow with path = renew flow.path binding }
    | Some { mode = In_out; _ } ->
      refuse at (named ^ " is lent for change (`inout`): a new value wouldn't reach the caller, so change it in place")
    (* A function changes nothing it didn't create (Steve's style, "pure
       from the outside"; the orchestrator's decision of 2026-12-17, which
       Steve may reverse: LANGUAGE.md 2.10): an owned name of the code
       around it gets no new value there, unless it holds a value (a
       string, a number), which nothing frees and anything may share. *)
    | Some { mode = Owned; owner; shape; _ } when owner <> flow.walk.function_scope && not (is_value shape) ->
      refuse at
        (Refusal_kinds.said Wrong
           (named ^ " is owned by the code around this function, and a function changes nothing it didn't create: give it a new value there, from this function's result (`): own T`), or lend it for change (`inout`) and change it in place"))
    | Some _ -> { flow with path = renew flow.path binding }
    | None -> flow)

let declared ~name ~slot ~mode ~shape (flow : flow) : flow =
  match variable slot with
  | Some binding ->
    let tracked = { binding; name; mode; status = Live; owner = flow.walk.function_scope; shape } in
    add_held flow.walk tracked;
    { flow with path = with_tracked flow.path tracked }
  | None -> flow

let owned_variable slot (flow : flow) =
  match variable slot with
  | Some binding -> (
    match tracked flow.path binding with
    | Some { mode = Owned | Owned_const; owner; _ } when owner = flow.walk.function_scope -> Some binding
    | Some _ | None -> None)
  | None -> None

let with_append (flow : flow) made =
  add_append flow.walk made;
  flow
