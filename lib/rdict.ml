(* Roc's Dict, for the parser's one kind: Str keys (Resolve.roc:20). The
   parser never iterates over a Dict, so its order is never seen here. *)

module Keys = Map.Make (String)

type 'v t = 'v Keys.t

let empty : 'v t = Keys.empty
let insert (t : 'v t) key value = Keys.add key value t
type get_error = Key_not_found

let get (t : 'v t) key : ('v, get_error) result =
  match Keys.find_opt key t with Some v -> Ok v | None -> Error Key_not_found
let contains (t : 'v t) key = Keys.mem key t
