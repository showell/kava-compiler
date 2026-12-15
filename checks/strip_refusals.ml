(* Hand-written, not generated. Which of kava's strip refusals the reader
   strips compare (compare_reader_strips.ml) holds end to end against the
   middle's own refusal, and which it leaves to a later layer: a library so
   the unit tests (test/test_middle.ml) can hold its rule.

   A strip refusal is one line, `kava: <why> (line L, column C)`. It names
   no step; its why may open with a word (`type` in `kava: type: ...`).
   Strip mode reads a program by KavaProgram.read_steps in order, the
   static cost check among them (it runs `Checked`), and stops at the
   first step that refuses:

     tokens ... found, handovers, block-functions, early-calls, cost,
     enforced-only, typing, contracts, arity

   The middle (Middle.Kava_program.typed) runs every one of them but cost
   (U6) and the contracts (U7). The rule's ground: kava passed every step
   before the one that refused, so the middle, running those of them it
   has, refuses no earlier; at the same step, with the same line.

   - `cost:` refusals are a later layer's (U6), not compared: kava may stop
     at cost before a fault the middle finds after it (at typing, say), and
     the claims step's `cost:` refusals can't be told from U6's by the line.
   - Every other refusal is made by a step the middle has, or by the
     contracts. A step the middle has either comes before cost, or comes
     after it and kava passed cost; either way leaving cost out can't move
     the middle's first refusal, so the line is compared, byte for byte.
   - Except the contracts': their refusals open with no word, so an
     unworded refusal is taken as the contracts' exactly when the middle
     passes the contracts' place: it reads the program, or refuses at
     arity, the one step after the contracts. A step the middle has that
     refused would have refused in the middle too, before arity, so these
     can only be the contracts'. Not compared (U7). An unworded refusal
     where the middle refuses at any other step is compared as the rest are.

   Its limit: a middle that wrongly reads a program kava refuses at an
   unworded step (found, say) lands with the contracts; compare_proved
   holds those steps against `.proved`, which tells the two apart. *)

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

(* The words whose refusals the summary names one by one, in its order;
   every other compared refusal is counted as the earlier steps'. *)
let named_words = [ "type"; "arity" ]

(* What the middle made of the program. *)
type middle =
  | Reads
  | Refuses of { line : string; at_arity : bool } (* its line as a strip refusal prints it *)

(* What the compare makes of a strip refusal [oracle]. *)
type verdict =
  | Matched of string (* compared, the middle's line the same: a named word, else "earlier" *)
  | Differs (* compared, the middle's line not the same, or none *)
  | Later_cost (* a `cost:` refusal: U6's *)
  | Later_contracts (* unworded, and the middle passes the contracts' place: U7's *)

let verdict ~oracle ~(middle : middle) =
  match (why_word oracle, middle) with
  | Some "cost", _ -> Later_cost
  | None, (Reads | Refuses { at_arity = true; _ }) -> Later_contracts
  | word, Refuses { line; _ } when line = oracle -> (
    match word with Some word when List.mem word named_words -> Matched word | Some _ | None -> Matched "earlier")
  | _, (Refuses _ | Reads) -> Differs
