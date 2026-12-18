type clause = { text : string; code : string; line : int }

type typed = { shape : Kava_types.shape; written : string }

type parameter_name = Named of string | Patterned
type parameter_type = Typed of typed | Untyped

type parameter = { name : parameter_name; shape : parameter_type; hold : Kava_types.hold; rest : bool; line : int; index : Tokens.index }

type result_type = Typed_result of { typed : typed; line : int } | Void | Untyped_result

type old = { local : string; code : string }

type contract = { parameters : parameter list; result : result_type; required : clause list; ensured : clause list; invariants : clause list; olds : old list }

type failure = { file : string; what : string; line : int }

type edge_guard = { argument_index : int; shape : Kava_types.shape; rest : bool; what : string; line : int }

val string_literal : string -> string

val guard : string -> failure -> string

val handed_over : file:string -> name:string -> line:int -> string

val entry_checks : string -> contract -> string

val exit_checks : string -> contract -> string

val edge_guards : contract -> edge_guard list

val edge_guard_test : edge_guard -> string

val helpers : string

val take_method : string

val expect_helpers : string
val expects_reported : string
