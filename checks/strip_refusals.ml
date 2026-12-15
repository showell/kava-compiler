(* Hand-written, not generated. Which of kava's strip refusals the reader
   strips compare (compare_reader_strips.ml) holds end to end against the
   middle's own refusal, and which it leaves to a later layer: a library so
   the unit tests (test/test_middle.ml) can hold its rule.

   A strip refusal is one line, `kava: <why> (line L, column C)`. It names
   no step, so its kind is the word that opens its why (`type` in `kava:
   type: ...`). Strip mode reads a program by KavaProgram.read_steps in
   order, the static cost check among them (it runs `Checked`), and stops
   at the first step that refuses:

     ... early-calls, cost, enforced-only, typing, contracts, arity

   - `type:` and `arity:` refusals are compared, byte for byte, with the
     middle's (Middle.Kava_program.typed). Kava made them at the reader, the
     type rules or the arity rule, so it passed every step before, cost
     and contracts among them. The middle runs every step but those two;
     a step kava passed can't refuse, so leaving it out can't move the
     first refusal, and the two lines must be the same.
   - `cost:` refusals are a later layer's (U6), not compared. Kava may have
     stopped at cost before a fault the middle finds at typing, since the
     middle has no cost check to stop it first.
   - Any other refusal is a later layer's too, not compared here: one with
     no word names no step, so a contracts refusal (U7) can't be told from
     one the middle makes. *)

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

(* The words whose refusals are compared, in the order the summary names
   them. *)
let compared_words = [ "type"; "arity" ]

(* What the compare makes of a strip refusal [oracle], given the middle's
   refusal line ([middle], None when it reads the program). *)
type verdict =
  | Matched of string (* a compared word's refusal, the middle's line the same *)
  | Differs (* a compared word's refusal, the middle's line not the same, or none *)
  | Later_cost (* a `cost:` refusal: U6's *)
  | Later_other (* any other: a step the line can't name *)

let verdict ~oracle ~middle =
  match why_word oracle with
  | Some word when List.mem word compared_words -> if middle = Some oracle then Matched word else Differs
  | Some "cost" -> Later_cost
  | Some _ | None -> Later_other
