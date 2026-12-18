let why_word line =
  let prefix = "kava: " in
  if not (String.starts_with ~prefix line) then None
  else
    let why = String.sub line (String.length prefix) (String.length line - String.length prefix) in
    match String.index_opt why ':' with
    | Some stop when stop > 0 && String.for_all (function 'a' .. 'z' | '-' -> true | _ -> false) (String.sub why 0 stop) ->
      Some (String.sub why 0 stop)
    | _ -> None

type proved = Proved_reads | Proved_refuses of { step : string; line : string }

let proved_outcome text =
  match String.split_on_char '\n' text with
  | "kava-proved 1" :: second :: _ -> (
    match String.split_on_char '\t' second with
    | [ "refused"; step; line; column; why ] -> Some (Proved_refuses { step; line = Printf.sprintf "kava: %s (line %s, column %s)\n" why line column })
    | [ "judged"; ("true" | "false") ] -> Some Proved_reads
    | _ -> None)
  | _ -> None

type compared_at = Typing | Arity | Earlier_steps

let compared_at step = match step with "typing" -> Typing | "arity" -> Arity | _ -> Earlier_steps

type verdict =
  | Matched of compared_at
  | Differs
  | Later_cost
  | Later_contracts
  | Oracles_apart

let steps_after_cost_held = [ "enforced-only"; "typing"; "arity" ]
let steps_after_cost_missing = [ "contracts"; "expects-cut" ]

let later_by_oracles ~strip ~proved =
  match proved with
  | Proved_refuses { step; line } when line = strip -> if step = "contracts" then Some Later_contracts else None
  | _ when why_word strip <> Some "cost" -> None
  | Proved_reads -> Some Later_cost
  | Proved_refuses { step; _ } ->
    if List.mem step steps_after_cost_held || List.mem step steps_after_cost_missing then Some Later_cost else None

let verdict ~strip ~proved ~middle =
  let unless_middle expected later = if middle = expected then later else Differs in
  match (later_by_oracles ~strip ~proved, proved) with
  | Some Later_contracts, _ -> unless_middle None Later_contracts
  | Some _, Proved_refuses { step; line } when List.mem step steps_after_cost_held -> unless_middle (Some line) Later_cost
  | Some _, _ -> unless_middle None Later_cost
  | None, Proved_refuses { line; step } when line = strip -> if middle = Some strip then Matched (compared_at step) else Differs
  | None, _ -> Oracles_apart
