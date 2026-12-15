(* Hand-written, not generated. Which of kava's strip refusals the reader
   strips compare (compare_reader_strips.ml) holds end to end against the
   middle's own refusal, and which it leaves to a later layer: a library so
   the unit tests (test/test_middle.ml) can hold its rule.

   A strip refusal is one line, `kava: <why> (line L, column C)`, naming no
   step. The program's `.proved` oracle names it: kava reads by
   KavaProgram.read_steps in order (their one home is READ_STEPS, in
   scripts/proved_format.shale), and stops at the first step that refuses.
   Strip mode runs every step; `.proved` runs every step but the static
   cost check, and the middle (Middle.Kava_program.typed) every step but
   cost and the contracts. So:

   - U6's: a `cost:` strip refusal that `.proved` doesn't make, line for
     line (it reads the program, or refuses at a step after cost). That is
     exactly kava's cost step refusing: every step before it passed, in
     `.proved` too, so only cost can have made a line `.proved` lacks. A
     `cost:` refusal of an earlier step (the claims') is `.proved`'s own
     line, so compared. The middle has no cost step, so it must answer as
     `.proved` does: read the program, or refuse with `.proved`'s line
     (none at the contracts or the expects' cut, steps it doesn't have
     either); any other answer differs.
   - U7's: `.proved` refuses at the contracts, with the strip refusal's
     line, and the middle, which has no contracts, reads the program; any
     other answer differs.
   - Compared: every other strip refusal `.proved` makes, line for line,
     at a step the middle has. The middle ran every step before that one
     (leaving out cost, which kava passed), so its first refusal must be
     the same line, byte for byte.
   - Oracles apart: anything else (`.proved` reads the program, or refuses
     with another line, and the strip refusal is no U6 case). Never
     defaulted: the compare fails, naming the program. *)

(* The word that opens [line]'s why: lowercase letters and hyphens, then a
   colon. None for a line that is no strip refusal or whose why opens with
   no such word. *)
let why_word line =
  let prefix = "kava: " in
  if not (String.starts_with ~prefix line) then None
  else
    let why = String.sub line (String.length prefix) (String.length line - String.length prefix) in
    match String.index_opt why ':' with
    | Some stop when stop > 0 && String.for_all (function 'a' .. 'z' | '-' -> true | _ -> false) (String.sub why 0 stop) ->
      Some (String.sub why 0 stop)
    | _ -> None

(* What a `.proved` oracle says of a program: it reads it, or refuses at a
   step, its line written as a strip refusal prints it. *)
type proved = Proved_reads | Proved_refuses of { step : string; line : string }

(* [text], a `kava-proved 1` oracle, read; None for anything else. *)
let proved_outcome text =
  match String.split_on_char '\n' text with
  | "kava-proved 1" :: second :: _ -> (
    match String.split_on_char '\t' second with
    | [ "refused"; step; line; column; why ] -> Some (Proved_refuses { step; line = Printf.sprintf "kava: %s (line %s, column %s)\n" why line column })
    | [ "judged"; ("true" | "false") ] -> Some Proved_reads
    | _ -> None)
  | _ -> None

(* Where a compared refusal is counted, as the summary names them. *)
type compared_at = Typing | Arity | Earlier_steps

let compared_at step = match step with "typing" -> Typing | "arity" -> Arity | _ -> Earlier_steps

(* What the compare makes of a strip refusal. *)
type verdict =
  | Matched of compared_at (* compared, the middle's line the same *)
  | Differs (* compared, the middle's line not the same, or none *)
  | Later_cost (* U6's *)
  | Later_contracts (* U7's *)
  | Oracles_apart (* `.proved` doesn't make the strip refusal, and it is no U6 case *)

(* [strip], the strip refusal; [proved], the `.proved` oracle; [middle],
   the middle's refusal line, None when it reads the program. *)
(* The read steps after kava's cost step that the middle has, and those it
   doesn't (READ_STEPS, scripts/proved_format.shale, is their order). *)
let steps_after_cost_held = [ "enforced-only"; "typing"; "arity" ]
let steps_after_cost_missing = [ "contracts"; "expects-cut" ]

let verdict ~strip ~proved ~middle =
  let unless_middle expected later = if middle = expected then later else Differs in
  match proved with
  | Proved_refuses { step; line } when line = strip ->
    if step = "contracts" then unless_middle None Later_contracts else if middle = Some strip then Matched (compared_at step) else Differs
  | _ when why_word strip <> Some "cost" -> Oracles_apart
  | Proved_reads -> unless_middle None Later_cost
  | Proved_refuses { step; line } ->
    if List.mem step steps_after_cost_held then unless_middle (Some line) Later_cost
    else if List.mem step steps_after_cost_missing then unless_middle None Later_cost
    else Oracles_apart

(* The oracles' half of [verdict]'s rule, with no middle: whether the
   committed strip refusal and `.proved` make the program a later layer's
   (U6's cost check, U7's contracts), whatever the middle now says of it:
   Some Later_cost, Some Later_contracts, or None. scripts/oracle_regen.shale
   (through commands/oracle_print.ml) refuses such a program, since the
   port's files of it are not the oracle's. *)
let later_by_oracles ~strip ~proved =
  match proved with
  | Proved_refuses { step; line } when line = strip -> if step = "contracts" then Some Later_contracts else None
  | _ when why_word strip <> Some "cost" -> None
  | Proved_reads -> Some Later_cost
  | Proved_refuses { step; _ } ->
    if List.mem step steps_after_cost_held || List.mem step steps_after_cost_missing then Some Later_cost else None
