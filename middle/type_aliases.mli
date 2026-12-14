(* A program's type aliases, `type Point = { x: number, y: number };`:
   scanned from the tokens before the reader reads a statement, so a type
   may name an alias declared anywhere in the file, each resolved once to a
   type that names no alias. Roc oracle: KavaTypingAliases
   (kava/roc/KavaTypingAliases.roc), its scan and its resolving; the alias
   statement's own reading (its `type_alias`) is the grammar's.

   The scan refuses, in the Roc's order: a type it can't read; no `;` after
   the type; an alias named as a builtin type; a second alias of one name;
   then, alias by alias in written order, one named as a class, and one
   whose expansion names itself or a type the program lacks. *)

(* The program's aliases, resolved, and where each declaration starts. *)
type t

(* The aliases of the tokens' top level (outside every bracket), or the
   first refusal, at its token. *)
val scanned : Tokens.t -> (t, Type_syntax.fault) result

(* The alias's name when the token at [index] starts an alias: `type Name =`,
   the three on one line, the name no infix word. *)
val alias_name_at : Tokens.t -> Tokens.index -> string option

(* Whether the scan found a top-level declaration starting at [index]. *)
val is_declaration_start : t -> Tokens.index -> bool

(* A type with each alias it names written out (array items, record fields
   and a Map's values, but not a Set's items, as the Roc); a name that is no
   alias is left as it is, for the type rules to find a class by. *)
val resolved : t -> Kava_types.shape -> Kava_types.shape
