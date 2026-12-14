(* A program's tokens as the reader reads them. Roc oracle: KavaTokens,
   with KavaState's token_at and past_closing. *)

type index = int

(* [past_closing_table.(i)] is the index past the closer of the opener at
   [i]; for a token that opens nothing it is unused ([i + 1] is the answer). *)
type t = { tokens : Lexer.token array; past_closing_table : index array }

type bracket = Opens | Closes | Neither

let bracket_role (kind : Lexer.token_kind) =
  match kind with
  | Punct ("(" | "[" | "{") | Template_head _ -> Opens
  | Punct (")" | "]" | "}") | Template_tail _ -> Closes
  | _ -> Neither

(* One pass with a stack of open indices. Counting depth from an opener at
   [i] first returns to 0 at the closer that pops [i] from this stack, so
   the two agree on every index; a closer with nothing open pops nothing,
   as the Roc's depth saturates at 0. *)
let built_past_closing_table (tokens : Lexer.token array) =
  let count = Array.length tokens in
  let table = Array.init count (fun i -> i + 1) in
  let open_indices = Stack.create () in
  Array.iteri
    (fun i (token : Lexer.token) ->
      match bracket_role token.kind with
      | Opens -> Stack.push i open_indices
      | Closes -> ( match Stack.pop_opt open_indices with Some opener -> table.(opener) <- i + 1 | None -> ())
      | Neither -> ())
    tokens;
  Stack.iter (fun opener -> table.(opener) <- count) open_indices;
  table

let of_text text =
  match Lexer.tokens text with
  | Error fault -> Error fault
  | Ok lexed ->
    let tokens = Array.of_list lexed in
    Ok { tokens; past_closing_table = built_past_closing_table tokens }

let count t = Array.length t.tokens

let first = 0
let next index = index + 1
let back index n = max 0 (index - n)
let previous index = back index 1
let plus index n = if n < 0 then invalid_arg (Printf.sprintf "Tokens.plus: %d tokens back from %d; an index only moves forward" n index) else index + n

let end_index t = Array.length t.tokens - 1

let clamped t index = if index < Array.length t.tokens then index else end_index t

let get t index = t.tokens.(clamped t index)

let start_offset t index = (get t index).position.offset

let end_offset t index = (get t index).end_offset

let past_closing t index =
  if index < Array.length t.tokens && bracket_role t.tokens.(index).kind = Opens then t.past_closing_table.(index) else index + 1

let index_at_offset t offset =
  let rec search low high =
    if low > high then None
    else
      let middle = (low + high) / 2 in
      let start = t.tokens.(middle).position.offset in
      if start = offset then Some middle else if start < offset then search (middle + 1) high else search low (middle - 1)
  in
  search 0 (Array.length t.tokens - 1)

let one_line t text ~first ~past =
  let out = Buffer.create 32 in
  let rec each index =
    if index < past then begin
      let start = start_offset t index in
      if index > first && start > end_offset t (previous index) then Buffer.add_char out ' ';
      Buffer.add_substring out text start (end_offset t index - start);
      each (next index)
    end
  in
  each first;
  Buffer.contents out
