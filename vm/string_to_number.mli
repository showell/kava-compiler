(* JavaScript's StringToNumber (ECMAScript 7.1.4.1.1), the number `Number(s)`
   gives for a string: the one home of a text read as a number.

   The text is trimmed of JavaScript's white space and line terminators at
   both ends (tab, line feed, vertical tab, form feed, carriage return,
   space, U+00A0, U+1680, U+2000 to U+200A, U+2028, U+2029, U+202F, U+205F,
   U+3000 and U+FEFF). What is left is read as:
   - nothing: 0;
   - a decimal, its sign optional: digits with an optional fraction, or a
     fraction alone (`12`, `1.`, `.5`, `-2.50`), then an optional exponent
     (`1e3`, `2E-7`); the nearest double, -0 for `-0`;
   - `Infinity`, signed or not;
   - an unsigned integer in hex, octal or binary (`0x1F`, `0o17`, `0b101`),
     the nearest double;
   and anything else is NaN (`12px`, `1_000`, `0x`, `+0x1`, `infinity`). *)

val of_text : string -> float

(* Whether a byte is one of the set's ASCII members (tab, line feed,
   vertical tab, form feed, carriage return, space): all of it that ASCII
   text can hold. *)
val is_ascii_space : int -> bool

(* The text without the white space above at the ends asked for: the one
   home of JavaScript's set, which `trim`, `trimStart` and `trimEnd` take
   off too. *)
val trimmed_ends : string -> trim_start:bool -> trim_end:bool -> string
