type position = Lexer.source_position
type quoted = { spelling : string; place : position }

let index_at tokens (position : position) : Tokens.index =
  match Tokens.index_at_offset tokens position.offset with
  | Some index -> index
  | None -> invalid_arg (Printf.sprintf "Trap_texts: a trap's anchor names line %d, column %d, where no token starts" position.line position.column)

let token_spelling tokens index =
  match (Tokens.get tokens index).kind with
  | Name text | Punct text -> text
  | _ -> invalid_arg "Trap_texts: a trap's anchor names a token that is neither a name nor a punctuator"

let quoted tokens (trap : Trap.t) =
  let place = trap.anchor.operator in
  let spelling =
    match trap.operation with
    | Item_trap (Indexed | Stored) -> "[]"
    | Item_trap Text_read -> ( match token_spelling tokens (index_at tokens place) with "[" -> "[]" | name -> name)
    | Integer_trap (Absolute, _) -> "Math.abs"
    | _ -> token_spelling tokens (index_at tokens place)
  in
  { spelling; place }

let quoted_text quoted = "`" ^ quoted.spelling ^ "`"
let place_text ~file (position : position) = Printf.sprintf "%s, line %d, column %d" file position.line position.column

type messages =
  | Overflow_message of string
  | Remainder_messages of { zero : string }
  | Division_messages of { overflow : string; zero : string }
  | Power_messages of { overflow : string; negative : string }
  | Conversion_message of { before : string; after : string }
  | Outside_message of string
  | Missing_message of string
  | Length_message of string
  | Narrowed_message of string
  | Silent

let messages ~file tokens (trap : Trap.t) =
  let quoted = quoted tokens trap in
  let placed = "(" ^ place_text ~file quoted.place ^ ")" in
  let said what = Printf.sprintf "kava: %s: %s %s" what (quoted_text quoted) placed in
  match trap.operation with
  | Integer_trap (operation, integer_type) -> (
    let named what = said (Kava_types.spelling (Whole integer_type) ^ " " ^ what) in
    match operation with
    | Overflow | Negated | Stepped _ | Absolute | Compound (Add_assign | Subtract_assign | Multiply_assign) -> Overflow_message (named "overflow")
    | Remainder | Compound Remainder_assign -> Remainder_messages { zero = named "remainder by zero" }
    | Divided | Floored -> Division_messages { overflow = named "overflow"; zero = named "division by zero" }
    | Powered -> Power_messages { overflow = named "overflow"; negative = named "power with a negative exponent" }
    | Converted ->
      Conversion_message
        { before = "kava: " ^ quoted.spelling ^ " of "; after = Printf.sprintf " traps: no %s holds it %s" (Kava_types.spelling (Whole integer_type)) placed }
    | Wrapped -> Silent)
  | Kept _ -> Silent
  | Item_trap Indexed -> Outside_message (said "item read outside the array")
  | Item_trap Stored -> Outside_message (said "item stored outside the array")
  | Item_trap Text_read -> Outside_message (said "item read outside the string")
  | Item_trap Missing -> Missing_message (said (quoted.spelling ^ " of a key the Map doesn't hold"))
  | Made_length -> Length_message (said "array made with a length outside 0 to 2^32 - 1")
  | Narrowed shape -> Narrowed_message (Printf.sprintf "kava: type: a value that isn't a %s written to %s %s" (Kava_types.spelling shape) (quoted_text quoted) placed)
