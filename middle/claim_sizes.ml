(* A cost claim's size. Roc oracle: KavaCostSize. *)

type measure = Value | Length
type atom = { root : string; measure : measure }
type term = Plain of atom | Difference of { larger : atom; smaller : string }
type claim_size = { text : string; terms : term list }

let without_spaces text =
  let out = Buffer.create (String.length text) in
  String.iter (fun byte -> if byte <> ' ' then Buffer.add_char out byte) text;
  Buffer.contents out

let is_word_byte byte : bool = match byte with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '$' -> true | _ -> false

(* One name: letters, digits, `_` and `$`, not starting with a digit. *)
let is_word text : bool =
  String.length text > 0 && (match text.[0] with '0' .. '9' -> false | _ -> true) && String.for_all is_word_byte text

let parsed_atom text =
  match String.split_on_char '.' text with
  | [ word ] when is_word word -> Some { root = word; measure = Value }
  | [ word; "length" ] when is_word word -> Some { root = word; measure = Length }
  | _ -> None

let parse text =
  let parsed_term piece =
    match String.split_on_char '-' piece with
    | [ plain ] -> Option.map (fun atom -> Plain atom) (parsed_atom plain)
    | [ larger; smaller ] when is_word smaller -> Option.map (fun larger -> Difference { larger; smaller }) (parsed_atom larger)
    | _ -> None
  in
  let rec terms read = function
    | [] -> Some { text; terms = List.rev read }
    | piece :: rest -> ( match parsed_term piece with Some term -> terms (term :: read) rest | None -> None)
  in
  terms [] (String.split_on_char '+' (without_spaces text))

let unread_text text =
  let sum = "a sum of names and `.length`s, `xs.length + k`" in
  let proved = "the function's `requires` proves `0 <= b` and `b <= a`" in
  let difference = "a difference `a - b` only when " ^ proved in
  Printf.sprintf "the claim's size `%s` isn't %s, or %s: write the size as one" text sum difference

let roots size =
  Long_lists.concat_map (function Plain atom -> [ atom.root ] | Difference { larger; smaller } -> [ larger.root; smaller ]) size.terms

let is_length size root : bool =
  let is_its_length atom : bool = String.equal atom.root root && atom.measure = Length in
  List.exists (function Plain atom -> is_its_length atom | Difference { larger; _ } -> is_its_length larger) size.terms
