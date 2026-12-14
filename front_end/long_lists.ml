(* List functions walked without the stack (long_lists.mli says why). *)

let map f items = List.rev (List.rev_map f items)

let mapi f items =
  let rec each i mapped_newest_first = function [] -> List.rev mapped_newest_first | item :: rest -> each (i + 1) (f i item :: mapped_newest_first) rest in
  each 0 [] items

let concat_map f items = List.rev (List.fold_left (fun newest_first item -> List.rev_append (f item) newest_first) [] items)

let append first second = List.rev_append (List.rev first) second

let combine firsts seconds =
  if List.compare_lengths firsts seconds <> 0 then invalid_arg "Long_lists.combine";
  List.rev (List.rev_map2 (fun first second -> (first, second)) firsts seconds)
