type measure = Value | Length
type atom = { root : string; measure : measure }
type term = Plain of atom | Difference of { larger : atom; smaller : string }
type claim_size = { text : string; terms : term list }

let without_spaces text =
  let out = Buffer.create (String.length text) in
  String.iter (fun byte -> if byte <> ' ' then Buffer.add_char out byte) text;
  Buffer.contents out

let is_word_byte byte : bool = match byte with 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '$' -> true | _ -> false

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

let tree_word (tree : Ast.expression) : string option =
  match tree with Name (word, _, _) -> Some word | Boolean truth -> Some (string_of_bool truth) | Null -> Some "null" | Undefined -> Some "undefined" | _ -> None

let tree_atom (tree : Ast.expression) : atom option =
  match tree with
  | Member { receiver; key = "length"; _ } -> Option.map (fun root -> { root; measure = Length }) (tree_word receiver)
  | _ -> Option.map (fun root -> { root; measure = Value }) (tree_word tree)

let terms_of_expression (size : Ast.expression) : term list option =
  let rec operands (tree : Ast.expression) after =
    match tree with
    | Binary { operator = (Add | Subtract) as operator; left; right; _ } -> operands left ((operator, right) :: after)
    | first -> (first, after)
  in
  let first, rest = operands size [] in
  let pieces =
    List.fold_left
      (fun (pieces : Ast.expression list list) ((operator : Operators.binary_operator), operand) ->
        match (operator, pieces) with
        | Subtract, piece :: earlier -> (operand :: piece) :: earlier
        | _ -> [ operand ] :: pieces)
      [ [ first ] ] rest
  in
  let term (piece : Ast.expression list) =
    match List.rev piece with
    | [ plain ] -> Option.map (fun atom -> Plain atom) (tree_atom plain)
    | [ larger; smaller ] -> ( match (tree_atom larger, tree_word smaller) with Some larger, Some smaller -> Some (Difference { larger; smaller }) | _ -> None)
    | _ -> None
  in
  let rec terms read = function [] -> Some read | piece :: rest -> ( match term piece with Some term -> terms (term :: read) rest | None -> None) in
  terms [] pieces

let unread_text text =
  let sum = "a sum of names and `.length`s, `xs.length + k`" in
  let proved = "the function's `requires` proves `0 <= b` and `b <= a`" in
  let difference = "a difference `a - b` only when " ^ proved in
  Printf.sprintf "the claim's size `%s` isn't %s, or %s: write the size as one" text sum difference

let roots size =
  Long_lists.concat_map (function Plain atom -> [ atom.root ] | Difference { larger; smaller } -> [ larger.root; smaller ]) size.terms
