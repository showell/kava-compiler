module String_set = Set.Make (String)
module String_map = Map.Make (String)

type enclosure = Looping | Switching | Loop_label of string | Block_label of string

type receiver = Outside_class_members | Constructing of Class_desugaring.class_code | In_method of Class_desugaring.class_code | In_static

type state = {
  tokens : Lexer.token array;
  close_indices : int array;
  token_index : int;
  functions : int;
  next_number : Ast.function_number;
  enclosing : enclosure list;
  class_names : String_set.t;
  classes : Class_desugaring.parsed_class String_map.t;
  parsed_class_names : String_set.t;
  class_table : Class_desugaring.class_table;
  receiver : receiver;
  depth : int;
}

let nesting_limit = 1000

let is_open (kind : Lexer.token_kind) : bool = match kind with Punct ("(" | "[" | "{") -> true | _ -> false

let is_close (kind : Lexer.token_kind) : bool = match kind with Punct (")" | "]" | "}") -> true | _ -> false

let bracket_close_indices (tokens : Lexer.token array) : int array =
  let end_index = Array.length tokens - 1 in
  let close_indices = Array.make (Array.length tokens) end_index in
  let _ =
    Array.fold_left
      (fun (index, open_indices) (token : Lexer.token) ->
        if is_open token.kind then (index + 1, index :: open_indices)
        else if is_close token.kind then
          match open_indices with
          | opened :: outer -> close_indices.(opened) <- index; (index + 1, outer)
          | [] -> (index + 1, [])
        else (index + 1, open_indices))
      (0, []) tokens
  in
  close_indices

let start (tokens : Lexer.token list) ~(class_names : string list) : state =
  let tokens = Array.of_list tokens in
  let count = Array.length tokens in
  if count > 0 && tokens.(count - 1).kind = End then
    { tokens; close_indices = bracket_close_indices tokens; token_index = 0; functions = 0; next_number = 0; enclosing = []; class_names = String_set.of_list class_names; classes = String_map.empty; parsed_class_names = String_set.empty; class_table = Class_desugaring.empty_class_table; receiver = Outside_class_members; depth = 0 }
  else invalid_arg "Parser_basics.start: the tokens must end with End"

let is_class_name (parser : state) name : bool = String_set.mem name parser.class_names

let parsed_class_named (parser : state) name : Class_desugaring.parsed_class option = String_map.find_opt name parser.classes

let state_inside (parser : state) enclosure = { parser with enclosing = Long_lists.append parser.enclosing [ enclosure ] }

let state_outside ~(inner : state) ~(outer : state) = { inner with enclosing = outer.enclosing }

let label_names (enclosing : enclosure list) =
  List.rev
    (List.fold_left
       (fun names each -> match each with Loop_label name | Block_label name -> name :: names | Looping | Switching -> names)
       [] enclosing)

let label_number (enclosing : enclosure list) name =
  let _, found = List.fold_left (fun (at, found) each -> (at + 1, if String.equal each name then at else found)) (0, 0) (label_names enclosing) in
  found

let token_at (parser : state) index = if index < Array.length parser.tokens then Some parser.tokens.(index) else None

let current_token (parser : state) =
  match token_at parser parser.token_index with
  | Some token -> token
  | None -> invalid_arg "Parser_basics.current_token: past the end token, which next_state never passes"

let next_token (parser : state) =
  match token_at parser (parser.token_index + 1) with Some token -> token | None -> current_token parser

let is_end parser : bool = (current_token parser).kind = End

let next_state parser = if is_end parser then parser else { parser with token_index = parser.token_index + 1 }

let is_punct parser text : bool = (current_token parser).kind = Punct text

let is_word parser text : bool = (current_token parser).kind = Name text

let current_position parser = (current_token parser).position

let consumed_end (parser : state) = if parser.token_index = 0 then 0 else parser.tokens.(parser.token_index - 1).end_offset

let fault_here parser why : Lexer.fault = { why; position = (current_token parser).position }

let fault_at site why : Lexer.fault = { why; position = site }

let token_text (kind : Lexer.token_kind) =
  match kind with
  | Number (number, _) -> Number_text.number_text number
  | Text _ -> "a string"
  | Name text | Punct text -> "`" ^ text ^ "`"
  | Template_whole _ | Template_head _ -> "a template literal"
  | Template_middle _ -> "the middle of a template literal"
  | Template_tail _ -> "the end of a template literal"
  | End -> "the end of the program"

let expect_punct parser text =
  if is_punct parser text then Ok (next_state parser)
  else Error (fault_here parser ("expected `" ^ text ^ "`, found " ^ token_text (current_token parser).kind))

let end_of_statement parser =
  let current = current_token parser in
  if is_punct parser ";" then Ok (next_state parser)
  else if is_punct parser "}" || current.kind = End || current.before = New_line then Ok parser
  else Error (fault_here parser ("expected `;` or a line break, found " ^ token_text current.kind))

let class_redeclared name = "unsupported: `" ^ name ^ "` declared again, a class's name"

let reserved_words =
  [ "break"; "case"; "catch"; "class"; "const"; "continue"; "debugger"; "default"; "delete"; "do"; "else"; "export"; "extends";
    "false"; "finally"; "for"; "function"; "if"; "import"; "in"; "instanceof"; "let"; "new"; "null"; "return"; "super";
    "switch"; "this"; "throw"; "true"; "try"; "typeof"; "var"; "void"; "while"; "with"; "yield"; "undefined" ]

let is_reserved text : bool = List.mem text reserved_words

let name_here (parser : state) what : (string * state, Lexer.fault) result =
  match (current_token parser).kind with
  | Name text when is_reserved text -> Error (fault_here parser ("`" ^ text ^ "` is a reserved word, not " ^ what))
  | Name text when is_class_name parser text -> Error (fault_here parser (class_redeclared text))
  | Name text -> Ok (text, next_state parser)
  | other -> Error (fault_here parser ("expected " ^ what ^ ", found " ^ token_text other))

let unsupported_word text =
  match text with
  | "class" -> Some "unsupported: class expressions"
  | "var" -> Some "unsupported: `var` (use `let` or `const`)"
  | "delete" -> Some "unsupported: `delete`"
  | "void" -> Some "unsupported: `void`"
  | "import" -> Some "unsupported: modules (`import`)"
  | "export" -> Some "unsupported: modules (`export`)"
  | "async" -> Some "unsupported: async functions"
  | "await" -> Some "unsupported: `await`"
  | "yield" -> Some "unsupported: generators (`yield`)"
  | "with" -> Some "unsupported: `with`"
  | "eval" -> Some "unsupported: `eval`"
  | "arguments" -> Some "unsupported: `arguments`"
  | "debugger" -> Some "unsupported: `debugger`"
  | _ -> None

let refuse_unsupported_word parser =
  match (current_token parser).kind with
  | Name text -> ( match unsupported_word text with Some why -> Error (fault_here parser why) | None -> Ok ())
  | _ -> Ok ()

let capture_since (parser : state) before : bool = parser.functions > before

let is_loop_start parser : bool =
  let rec past_labels parser labels =
    match (current_token parser).kind with
    | Name ("for" | "while" | "do") -> true
    | Name text when labels < nesting_limit && (next_token parser).kind = Punct ":" && not (is_reserved text) ->
      past_labels (next_state (next_state parser)) (labels + 1)
    | _ -> false
  in
  past_labels parser 0

let after_part parser close what =
  if is_punct parser "," then Ok (next_state parser)
  else if is_punct parser close then Ok parser
  else Error (fault_here parser ("expected `,` or `" ^ close ^ "` in " ^ what ^ ", found " ^ token_text (current_token parser).kind))

let matching_close (parser : state) =
  if is_open (current_token parser).kind then parser.close_indices.(parser.token_index)
  else invalid_arg "Parser_basics.matching_close: the current token opens no bracket"

let close_precedes parser (kind : Lexer.token_kind) =
  match token_at parser (matching_close parser + 1) with Some current -> current.kind = kind | None -> false

let is_pattern_assignment parser : bool = (is_punct parser "[" || is_punct parser "{") && close_precedes parser (Punct "=")

let is_infix_word word : bool = match word with "in" | "of" | "instanceof" -> true | _ -> false

let is_alias_start (parser : state) : bool =
  is_word parser "type"
  &&
  match (token_at parser (parser.token_index + 1), token_at parser (parser.token_index + 2)) with
  | Some { kind = Name word; before = Same_line; _ }, Some { kind = Punct "="; before = Same_line; _ } -> not (is_infix_word word)
  | _ -> false

let alias_name (parser : state) = match (next_token parser).kind with Name word -> word | _ -> ""

let past_written (parser : state) at : int option = match Written_type.read parser.tokens at with Ok reading -> Some reading.next | Error _ -> None

let after_binding (parser : state) =
  let past =
    if is_punct parser "[" || is_punct parser "{" then { parser with token_index = min (matching_close parser + 1) (Array.length parser.tokens - 1) }
    else next_state parser
  in
  if is_punct past ":" then match past_written past (past.token_index + 1) with Some next -> { past with token_index = next } | None -> past else past

let is_arrow_start parser : bool =
  match (current_token parser).kind with
  | Name _ -> (next_token parser).kind = Punct "=>"
  | Punct "(" -> (
    let past = matching_close parser + 1 in
    match token_at parser past with
    | Some { kind = Punct "=>"; _ } -> true
    | Some { kind = Punct ":"; _ } -> (
      match past_written parser (past + 1) with Some next -> (match token_at parser next with Some current -> current.kind = Punct "=>" | None -> false) | None -> false)
    | _ -> false)
  | _ -> false

let refuse_operator parser (puncts : string list) why =
  match (current_token parser).kind with
  | Punct text when List.mem text puncts -> Error (fault_here parser (why ^ " (`" ^ text ^ "`)"))
  | _ -> Ok ()

let refusal_here parser (refusal : Shared_refusal.t) : ('a, Lexer.fault) result =
  Error (fault_here parser (Shared_refusal.refusal_text refusal))

let property_name parser : (string * state, Lexer.fault) result =
  match (current_token parser).kind with
  | Name text -> Ok (text, next_state parser)
  | Punct "#" -> refusal_here parser Private_names
  | other -> Error (fault_here parser ("expected a property's name after `.`, found " ^ token_text other))
