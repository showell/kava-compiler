(* The reader's vocabulary. Roc oracle: KavaReaderSyntax. *)

module S = Reader_state

type stop = Statement_end | Declarator_end | Element_end | Close | Colon | Clause_end | Where_end

let is_clause_word (kind : Lexer.token_kind) : bool = match kind with Name ("requires" | "ensures" | "cost") -> true | _ -> false

let is_clause_start (kind : Lexer.token_kind) : bool =
  match kind with
  | Name word -> not (Reader_words.is_infix_word word)
  | Number _ | Text _ | Template_whole _ | Template_head _ | Punct ("!" | "~") -> true
  | _ -> false

let is_compound_assignment text : bool =
  match text with
  | "+=" | "-=" | "*=" | "/=" | "%=" | "**=" | "<<=" | ">>=" | ">>>=" | "&=" | "|=" | "^=" | "&&=" | "||=" | "??=" -> true
  | _ -> false

(* Whether an expression goes on past a line break between [previous] and
   [next], where JavaScript inserts no `;`. *)
let is_continued (previous : Lexer.token_kind) (next : Lexer.token_kind) : bool =
  match next with
  | Punct ("++" | "--" | "{" | "!" | "~") -> false
  | Punct _ | Template_whole _ | Template_head _ -> true
  | _ -> (
    match previous with
    | Punct (")" | "]" | "}" | "++" | "--") -> false
    | Punct _ -> true
    | Name ("typeof" | "new" | "in" | "of" | "instanceof" | "void" | "delete") -> true
    | _ -> false)

let is_ghost_start (kind : Lexer.token_kind) : bool =
  match kind with Name word -> not (Reader_words.is_infix_word word) | Punct "{" -> true | _ -> false

let is_callee_end (before : Lexer.token_kind) : bool =
  match before with
  | Name word -> (not (Reader_words.is_keyword word)) || word = "this" || word = "super"
  | Punct (")" | "]") | Template_whole _ | Template_tail _ -> true
  | _ -> false

let misplaced_clause word =
  match word with
  | "invariant" -> "`invariant` goes after a loop's head, or among a class's members"
  | "cost" -> "`cost` goes after a function's parameters or a loop's head"
  | _ -> "`" ^ word ^ "` goes between a function's parameters and its body"

let statement_end st =
  let current = S.token st in
  if S.is_punct st ";" then S.advance st
  else if S.is_closer current.kind || current.before = Lexer.New_line then ()
  else S.refuse st ("expected `;` or a line break, found " ^ S.spelling st (S.at st))

let ended_at st : S.ending =
  let last = Tokens.previous (S.at st) in
  let end_offset = Tokens.end_offset (S.tokens st) last in
  match (S.token_at st last).kind with Punct ";" -> Written_semicolon { end_offset } | _ -> Inserted_semicolon { end_offset }

let skip_comma st closer =
  if S.is_punct st "," then S.advance st
  else if S.is_punct st closer then ()
  else S.refuse st ("expected `,` or `" ^ closer ^ "`, found " ^ S.spelling st (S.at st))

let is_stopped st ~stop ~first : bool =
  let current = S.token st in
  let kind = current.kind in
  if S.is_closer kind || (match kind with Punct ";" -> true | _ -> false) then true
  else
    let line_ends () = S.at st > first && current.before = Lexer.New_line && not (is_continued (S.previous_token st).kind kind) in
    let is_comma : bool = match kind with Punct "," -> true | _ -> false in
    let clause_ends () = is_clause_word kind || match kind with Punct ("{" | "=>") -> true | _ -> false in
    match stop with
    | Statement_end -> line_ends ()
    | Declarator_end -> is_comma || line_ends ()
    | Element_end -> is_comma
    | Close -> false
    | Colon -> ( match kind with Punct ":" -> true | _ -> false)
    | Clause_end -> clause_ends ()
    | Where_end -> clause_ends () || is_comma

let is_arrow st : bool =
  let tokens = S.tokens st in
  let past = Tokens.past_closing tokens (S.at st) in
  let is_arrow_head (kind : Lexer.token_kind) : bool = is_clause_word kind || match kind with Punct "=>" -> true | _ -> false in
  let after = (Tokens.get tokens past).kind in
  if is_arrow_head after then true
  else
    match after with
    | Punct ":" -> (
      match Type_syntax.shape_at tokens (Tokens.next past) with
      | Ok read -> is_arrow_head (Tokens.get tokens read.next).kind
      | Error _ -> false)
    | _ -> false

let is_size_start st : bool =
  let is_named : bool = match (S.next_token st).kind with Name word -> not (Reader_words.is_keyword word) | _ -> false in
  is_named && match (S.token_at st (Tokens.plus (S.at st) 2)).kind with Punct "(" -> true | _ -> false
