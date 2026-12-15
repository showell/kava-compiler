(* Erasing a program's `expect` statements. Roc oracle:
   KavaOutput.roc:63-74 (`is_inside`, `erased`). *)

(* Whether [edit] is inside one of [spans] (the expects' deletions, in
   written order, apart): a binary search for the last span starting at or
   before it. *)
let is_inside (spans : Edits.span array) edit : bool =
  let taken = Edits.edit_span edit in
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

(* Each edit is tested against the deletion's span, the expect's bytes
   with the spaces it takes, not the expect's own: an edit in those spaces
   would overlap the deletion. (The Roc tests the expect's own span.) *)
let erased (facts : Reader_facts.t) edits =
  let deletions = Long_lists.map (fun expected -> Edits.deletion facts.text (Reader_facts.expect_span facts expected) Edits.Spaces_after) facts.expects in
  let deletion_table = Array.of_list deletions in
  let kept = List.filter (fun edit -> not (is_inside deletion_table edit)) edits in
  Long_lists.append kept (Long_lists.map Edits.cut deletions)
