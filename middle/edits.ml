type span = { start : int; stop : int }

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

let blanked text spans =
  let out = Bytes.of_string text in
  List.iter
    (fun span ->
      for i = span.start to span.stop - 1 do
        if Bytes.get out i <> '\n' then Bytes.set out i ' '
      done)
    spans;
  Bytes.to_string out
