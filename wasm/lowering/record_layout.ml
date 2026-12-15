(* Each record's entry order (the wasm design's 3.10, the W6 plan's 3 and its
   Q2): the one home of where an object's field sits among its entries.

   kava's equality takes a record's fields in any order (Kava_types.equal),
   so a value of `{ y, x }` may flow into a place typed `{ x, y }`; the
   entry order can't be either place's own. It is a fact of the field set,
   program-wide: the order of the first record type with those fields that
   typing proved, by the byte offset of the place it proved it at (a
   binding, an operation's site, a parameter or a function's result),
   nested records and an array's items included. Every object of the set,
   whatever order its literal or its type is written in, has its entries
   in that order; a literal evaluates its values in its own written order
   (the design's 3.9) and stores each at its field's entry. A key written
   twice keeps its first place. *)

type t = (string, string list) Hashtbl.t

(* A field set's key: its names, sorted, each once. *)
let key names = String.concat "\000" (List.sort_uniq compare names)

(* A record's names in written order, each once, its first place kept. *)
let names_once (fields : (string * Kava_types.shape) list) =
  List.rev
    (List.fold_left (fun seen (name, _) -> if List.mem name seen then seen else name :: seen) [] fields)

let rec records_found offset (shape : Kava_types.shape) found =
  match shape with
  | Record fields ->
      List.fold_left (fun found (_, field) -> records_found offset field found) ((offset, names_once fields) :: found) fields
  | Array_of item | Set_of item -> records_found offset item found
  | Map_of (k, v) -> records_found offset v (records_found offset k found)
  | Number | Whole _ | Text | Boolean | Big | Instance _ -> found

let of_typing (typing : Typing_facts.t) : t =
  let found = ref [] in
  let add (position : Lexer.source_position) shape = found := records_found position.offset shape !found in
  Typing_facts.Position_map.iter add typing.binding_shapes;
  Typing_facts.Site_map.iter (fun (site : Typing_facts.site) shape -> add site.position shape) typing.operation_shapes;
  Typing_facts.Function_map.iter
    (fun _ (signature : Typing_facts.signature) ->
      List.iter (fun (p : Typing_facts.parameter) -> Option.iter (add p.position) p.shape) signature.parameters;
      Option.iter (add signature.position) signature.result)
    typing.signatures;
  let orders = Hashtbl.create 16 in
  List.iter
    (fun (_, names) -> let k = key names in if not (Hashtbl.mem orders k) then Hashtbl.replace orders k names)
    (List.stable_sort (fun (a, _) (b, _) -> compare a b) (List.rev !found));
  orders

(* The order of the record [fields]' set. *)
let order (layouts : t) (fields : (string * Kava_types.shape) list) =
  let names = names_once fields in
  match Hashtbl.find_opt layouts (key names) with
  | Some order -> order
  | None -> names

(* The entry index of [field] in [fields]' record. *)
let index layouts fields field =
  let rec find i = function
    | [] -> invalid_arg ("Record_layout: no field " ^ field)
    | name :: rest -> if name = field then i else find (i + 1) rest
  in
  find 0 (order layouts fields)
