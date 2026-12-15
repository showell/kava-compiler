(* The changes kava makes to a program's text. Roc oracle: Edits. *)

type span = { start : int; stop : int }

type edit =
  | Insert of { at : int; text : string }
  | Replace of { span : span; text : string }

let insertion at text = Insert { at; text }

let edit_span = function Insert { at; _ } -> { start = at; stop = at } | Replace { span; _ } -> span

let replacement span text =
  if span.stop < span.start then invalid_arg (Printf.sprintf "Edits.replacement: a span that stops (%d) before it starts (%d)" span.stop span.start)
  else if span.stop > span.start then Replace { span; text }
  else Insert { at = span.start; text }

let cut span = replacement span ""

type side = Spaces_before | Spaces_after

let is_space_at text at : bool = at < String.length text && (match text.[at] with ' ' | '\t' | '\r' -> true | _ -> false)

let deletion text span side =
  let rec back at = if at > 0 && is_space_at text (at - 1) then back (at - 1) else at in
  let rec forward at = if is_space_at text at then forward (at + 1) else at in
  let before = back span.start and after = forward span.stop in
  let starts_line = before = 0 || text.[before - 1] = '\n' in
  let ends_line = after >= String.length text || text.[after] = '\n' in
  if starts_line && ends_line then { start = before; stop = after }
  else match side with Spaces_before -> { span with start = before } | Spaces_after -> { span with stop = after }

let edit_start = function Insert { at; _ } -> at | Replace { span; _ } -> span.start

(* Edits.roc's order_of, less its numbering: List.stable_sort keeps the
   given order where this says neither comes first. *)
let edit_order left right =
  match compare (edit_start left) (edit_start right) with
  | 0 -> (
    match (left, right) with
    | Insert _, Replace _ -> -1
    | Replace _, Insert _ -> 1
    | Insert _, Insert _ | Replace _, Replace _ -> 0)
  | other -> other

let text_with text edits =
  let out = Buffer.create (String.length text + 64) in
  let rec go at = function
    | [] ->
      Buffer.add_substring out text at (String.length text - at);
      Ok (Buffer.contents out)
    | edit :: rest ->
      let start = edit_start edit in
      if start < at then Error (`Overlapping start)
      else begin
        Buffer.add_substring out text at (start - at);
        match edit with
        | Insert { text = inserted; _ } ->
          Buffer.add_string out inserted;
          go start rest
        | Replace { span; text = put } ->
          Buffer.add_string out put;
          for i = span.start to span.stop - 1 do
            if text.[i] = '\n' then Buffer.add_char out '\n'
          done;
          go span.stop rest
      end
  in
  go 0 (List.stable_sort edit_order edits)

let blanked text spans =
  let out = Bytes.of_string text in
  List.iter
    (fun span ->
      for i = span.start to span.stop - 1 do
        if Bytes.get out i <> '\n' then Bytes.set out i ' '
      done)
    spans;
  Bytes.to_string out
