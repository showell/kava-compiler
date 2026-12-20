type position = Lexer.source_position

type quoted = { spelling : string; place : position }

val quoted : Tokens.t -> Trap.t -> quoted

val quoted_text : quoted -> string

val place_text : file:string -> position -> string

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

val messages : file:string -> Tokens.t -> Trap.t -> messages
