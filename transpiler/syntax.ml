(* Roc's syntax as the transpiler reads it: the typed form of roc-ast's flat
   tree, built by reader.ml. These types are the transpiler's spine: every
   later step reads them, never the flat tree.

   Every node keeps roc-ast's number, kind and span ([located]), so a
   refusal can say where it is and the checker's types (checked_types.ml)
   can be joined to it by span. A construct the reader has no shape for
   becomes [Unread_*], and the reader reports it as a refusal: the tree
   stays whole, and nothing is guessed. *)

type 'shape located = {
  id : int;  (** roc-ast's number for the node *)
  roc_kind : string;  (** roc-ast's kind for the node: `e-binop`, `s-while` *)
  span : Span.t option;  (** none where roc-ast gives none (`e-match`) *)
  shape : 'shape;
}

(* A name as Roc writes it: `Lexer.byte_at` is qualified by `Lexer`; a
   mutable variable's `$` stays part of its base, as Roc spells it. *)
type name = { qualifier : string option; base : string }

type type_expression = type_shape located

and type_shape =
  | Type_name of string  (** `U64`, `Lexer.Scan` *)
  | Type_apply of { constructor : string; arguments : type_expression list }  (** `List(U8)` *)
  | Type_function of { parameters : type_expression list; result : type_expression }
  | Type_record of record_field_type list
  | Type_tag_union of tag_type list
  | Type_variable of string  (** `a` in `At(a)` *)
  | Type_tuple of type_expression list  (** `(Str, Shape)`: two or more items *)
  | Unread_type of string

and record_field_type = { field_name : string; field_type : type_expression }

and tag_type = { tag_name : string; payload_types : type_expression list }

type pattern = pattern_shape located

and pattern_shape =
  | Binding of string  (** `x` *)
  | Wildcard  (** `_` *)
  | Tag_pattern of { tag : string; payloads : pattern list }  (** `Ok(x)` *)
  | Character_pattern of string  (** `'n'`, its source text, quotes and all *)
  | Tuple_pattern of pattern list  (** `(a, b)` *)
  | List_pattern of pattern list  (** `[a, "length"]`: exactly these items, no `..` rest *)
  | String_pattern of string  (** `"class"`, its source text between the quotes *)
  | Alternatives of pattern list  (** `A | B` *)
  | Record_pattern of (string * pattern) list
      (** `{ kind, place: p }`: each field and the pattern it binds (`kind` binds `kind`) *)
  | As_pattern of { inner : pattern; name : string }  (** `MapOf(_) as cell`: the value [inner] matches, bound to [name] *)
  | Integer_pattern of string  (** `0`, its source text; the checker says which type *)
  | Unread_pattern of string

type binary_operator =
  | Equal
  | Not_equal
  | Less
  | Less_or_equal
  | Greater
  | Greater_or_equal
  | Plus
  | Minus
  | Times
  | Divide  (** `/`: F64's IEEE division *)
  | Divide_truncated  (** `//`: an integer's quotient, toward zero; a zero divisor crashes *)
  | And
  | Or
  | Default_on_error  (** `??`: the value of an `Ok`, else the right side *)

type expression = expression_shape located

and expression_shape =
  | Integer of string  (** its source text; the checker says which type *)
  | Fraction of string
  | Character of string  (** `'\n'`, its source text, quotes and all *)
  | String_literal of string_part list
  | Variable of name
  | Tag of string  (** a tag with no payload: `End`, `True` *)
  | Call of { callee : expression; arguments : expression list }  (** also a tag with payloads *)
  | Method_call of { receiver : expression; method_name : string; arguments : expression list }
  | Field_access of { record : expression; field : string }
  | Binary of { operator : binary_operator; left : expression; right : expression }
  | Not of expression
  | Negate of expression  (** unary `-` *)
  | Tuple of expression list  (** `(a, b)` *)
  | Parenthesized of expression
  | If of { condition : expression; then_branch : expression; else_branch : expression option }
  | Match of { scrutinee : expression; branches : branch list }
  | Lambda of { parameters : pattern list; body : expression }
  | Block of statement list  (** its value is its last statement's, an expression *)
  | Record of { base : expression option; fields : field_value list }  (** [base]: `{ ..r, f: v }` *)
  | List_literal of expression list
  | Try_or_return of expression  (** `e?` *)
  | Return_expression of expression  (** `return e` where a value is due, as a match branch *)
  | Crash of expression
  | Unread of string

and string_part = Text of string | Interpolation of expression

and branch = { pattern : pattern; guard : expression option; body : expression }

and field_value = { label : string; value : expression }

and statement = statement_shape located

and statement_shape =
  | Let of { pattern : pattern; bound : expression }  (** `x = e` *)
  | Var of { variable : string; initial : expression }  (** `var $x = e` *)
  | Assign of { variable : string; assigned : expression }  (** `$x = e` *)
  | Return of expression
  | While of { condition : expression; body : expression }
  | For of { item : pattern; items : expression; body : expression }
  | Annotation of { annotated : string; annotation : type_expression }
  | Expression_statement of expression
  | Unread_statement of string

(* How a type is declared: `Name : ...` is a structural alias, the type it
   names; `Name := ...` (nominal) and `Name :: ...` (opaque) are each a type
   of their own, with their own methods, never equal to another of the same
   shape. A type the transpiler names (an anonymous union or record) is an
   alias. *)
type type_kind = Alias | Nominal

(* `Token : { kind : ..., line : U64 }`, inside the module's `.{ }`. *)
type type_declaration = {
  type_declaration_span : Span.t option;
  named_for : string option;
      (** for a type the transpiler named (an anonymous record or union), where it sits *)
  type_kind : type_kind;
  type_name : string;
  type_parameters : string list;
  definition : type_expression;
}

(* `scan_one : ...` then `scan_one = |src, scanner| ...`. *)
type definition = {
  definition_span : Span.t option;
  definition_name : string;
  annotation : type_expression option;
  definition_value : expression;
}

(* A type module, `Lexer :: [].{ ... }`: the declarations inside its braces. *)
type roc_module = {
  module_name : string;
  type_declarations : type_declaration list;
  definitions : definition list;
  expects : int;  (** top-level `expect`s: tests, not part of the module's code; not translated yet *)
  imports : string list;  (** the modules it imports (`import Lexer`), the only ones whose types it may name *)
}

(* An expression's own parts: the expressions directly inside it. *)
let parts (e : expression) =
  match e.shape with
  | Integer _ | Fraction _ | Character _ | Variable _ | Tag _ | Unread _ | Block _ -> []
  | String_literal pieces -> List.filter_map (function Text _ -> None | Interpolation e -> Some e) pieces
  | Call { callee; arguments } -> callee :: arguments
  | Method_call { receiver; arguments; _ } -> receiver :: arguments
  | Field_access { record; _ } -> [ record ]
  | Binary { left; right; _ } -> [ left; right ]
  | Not e | Negate e | Parenthesized e | Try_or_return e | Return_expression e | Crash e -> [ e ]
  | If { condition; then_branch; else_branch } -> condition :: then_branch :: Option.to_list else_branch
  | Match { scrutinee; branches } -> scrutinee :: List.concat_map (fun (b : branch) -> Option.to_list b.guard @ [ b.body ]) branches
  | Lambda { body; _ } -> [ body ]
  | Record { base; fields } -> Option.to_list base @ List.map (fun f -> f.value) fields
  | List_literal items | Tuple items -> items

let statement_parts (s : statement) =
  match s.shape with
  | Let { bound = e; _ } | Var { initial = e; _ } | Assign { assigned = e; _ } | Return e | Expression_statement e -> [ e ]
  | While { condition; body } -> [ condition; body ]
  | For { items; body; _ } -> [ items; body ]
  | Annotation _ | Unread_statement _ -> []
