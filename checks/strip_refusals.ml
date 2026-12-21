type proved = Proved_reads | Proved_refuses of { step : string; line : string }

let proved_outcome text =
  match String.split_on_char '\n' text with
  | "kava-proved 1" :: second :: _ -> (
    match String.split_on_char '\t' second with
    | [ "refused"; step; line; column; why ] -> Some (Proved_refuses { step; line = Printf.sprintf "kava: %s (line %s, column %s)\n" why line column })
    | [ "traps"; _ ] -> Some Proved_reads
    | _ -> None)
  | _ -> None

type compared_at = Typing | Arity | Earlier_steps

let compared_at step = match step with "typing" -> Typing | "arity" -> Arity | _ -> Earlier_steps

type verdict =
  | Matched of compared_at
  | Differs
  | Oracles_apart

let verdict ~strip ~proved ~middle =
  match proved with
  | Proved_refuses { line; step } when line = strip -> if middle = Some strip then Matched (compared_at step) else Differs
  | Proved_refuses _ | Proved_reads -> Oracles_apart
