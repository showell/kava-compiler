(* Erasing a program's `expect` statements. Roc oracle:
   KavaOutput.roc:63-74 (`is_inside`, `erased`). *)

(* The bytes an edit takes: an insertion's is empty, at its byte. *)
let edit_span (edit : Edits.edit) : Edits.span =
  match edit with Insert { at; _ } -> { start = at; stop = at } | Replace { span; _ } -> span

(* Whether [edit] is inside one of [spans] (the expects', in written order,
   apart): a binary search for the last span starting at or before it. *)
let is_inside (spans : Edits.span array) edit : bool =
  let taken = edit_span edit in
  let rec last_starting low high found =
    if low > high then found
    else
      let middle = (low + high) / 2 in
      if spans.(middle).start <= taken.start then last_starting (middle + 1) high (Some spans.(middle)) else last_starting low (middle - 1) found
  in
  match last_starting 0 (Array.length spans - 1) None with
  | None -> false
  | Some span ->
    let is_within : bool = taken.start >= span.start && taken.stop <= span.stop in
    let is_edge : bool = taken.stop = taken.start && (taken.start = span.start || taken.start = span.stop) in
    is_within && not is_edge

let erased (facts : Reader_facts.t) edits =
  let spans = Long_lists.map (Reader_facts.expect_span facts) facts.expects in
  let span_table = Array.of_list spans in
  let kept = List.filter (fun edit -> not (is_inside span_table edit)) edits in
  Long_lists.append kept (Long_lists.map (fun span -> Edits.cut (Edits.deletion facts.text span Edits.Spaces_after)) spans)
