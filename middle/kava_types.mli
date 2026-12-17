(* Kava's types: their shapes, their spelling, and the JavaScript a checked
   build tests one with. Roc oracle: KavaTypes (kava/roc/KavaTypes.roc);
   the reading of a written type is Type_syntax's. *)

(* A type. A record keeps its fields as written, in that order, duplicates
   included: checked mode's test names them in that order. *)
type shape =
  | Number
  | Whole of Kava_integers.integer_type
  | Text
  | Boolean
  | Big
  | Array_of of shape
  | Record of (string * shape) list
  | Instance of string
  | Map_of of shape * shape
  | Set_of of shape
  | Union of union

(* A tagged union (LANGUAGE.md, "Tagged unions"): declared only as a type
   alias's whole definition, `type Fit = { tag: "NoRoom" } | { tag:
   "Prefix", len: i64 };`, so it carries that alias's name, which spells
   it in messages. Each variant is its tag and its payload, the fields
   written after `tag`, in written order, each a scalar (Type_aliases
   holds that). Two unions are one type when their variants are, in any
   order (structural, as an alias is exactly its definition). *)
and union = { name : string; variants : variant list }

and variant = { tag : string; payload : (string * shape) list }

(* How a value is held: shared, handed over (`own`), lent (`lent`) or lent
   for change (`inout`). The one home of the type; the Roc declares it
   three times. *)
type hold = Shared | Owned | Lent | In_out

(* Whether a value of the type is a value: nothing in it can change, so a
   copy of it is the value itself (a scalar, a string or a union). The one
   home of that line, which ownership (Ownership_holds.is_value) and
   typing (Typing_shapes.is_changeable) both read. *)
val is_value : shape -> bool

(* Whether a Map's key or a Set's item may be of the type: a string or an
   integer. The one home of the key rule: Type_syntax refuses any other
   key as written, and Typing_texts' fixes never retype a key otherwise. *)
val is_key : shape -> bool

(* A type as messages spell it: `number`, `i32`, `T[]`, `Map<K, V>`,
   `Set<T>`, a class's name, and a record as `{ a: T, b: U }` with its
   `name: type` texts sorted by their bytes, so two records of the same
   fields spell alike, in whatever order they were written. *)
val spelling : shape -> string

(* A union's tags in the order of their bytes: the one order every reader
   of a union's tags uses (on the compiled targets a variant's tag is its
   index here). *)
val tags : union -> string list

(* The variant of the union whose tag is the text, if any. *)
val tagged_variant : union -> string -> variant option

(* Whether two types are one: a scalar by its constructor, any other type
   by its spelling, a record's fields in any order, a class kept apart
   from a scalar of its name. The Roc's is_eq compares bare spellings, so
   there a class named `number` is the type `number`; here it is a class. *)
val equal : shape -> shape -> bool

(* The JavaScript that is true when [subject] holds a value of the type;
   the `$kava_is_*` functions it calls are Check_texts.helpers'. *)
val check_text : shape -> string -> string
