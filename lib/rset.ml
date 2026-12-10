(* Roc's Set, for the parser's one kind: Strs. The parser never iterates
   over a Set, so its order is never seen here. *)

module Items = Set.Make (String)

type t = Items.t

let empty () : t = Items.empty
let insert (t : t) item = Items.add item t
let contains (t : t) item = Items.mem item t

let from_list items =
  let out = ref Items.empty in
  Rlist.iter items (fun item -> out := Items.add item !out);
  !out
