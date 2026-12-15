(* What typing holds at a call or an operator: its operands converted as
   Coercions allows. Roc oracle: KavaTypingArguments. *)

module State = Typing_state

(* A refusal when typed code converts a value its type doesn't allow; each
   operand its code and what the walk proved of it. Untyped code is held to
   nothing. *)
let texts_coerced (state : State.t) ~site ~(operands : ((unit -> string) * Known.known) list) ~at =
  if State.is_held_code state then begin
    let seen = Long_lists.map (fun (text, known) : Coercions.operand -> { evidence = Typing_shapes.evidence known; text }) operands in
    match Coercions.check_operands site seen with
    | Ok () -> ()
    | Error why ->
      let said =
        List.fold_left
          (fun said (text, (known : Known.known)) ->
            match known with
            | Unknown { why = Builtin_arithmetic (Some root) as rooted; _ } ->
              "`" ^ text () ^ "` has no proved type (it " ^ Typing_texts.reason rooted ^ "): " ^ Typing_texts.typed_root_fix root
            | _ -> said)
          why operands
      in
      State.coercion_refused state at said
  end

let operands_coerced state ~site ~(operands : (Ast.expression * Known.known) list) ~at =
  texts_coerced state ~site ~operands:(Long_lists.map (fun (code, known) -> ((fun () -> Expression_text.spelling code), known)) operands) ~at
