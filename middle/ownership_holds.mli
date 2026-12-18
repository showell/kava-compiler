val first_place : Ast.expression -> Lexer.source_position option

val reach_start : Ast.expression -> Lexer.source_position

type reach = Item | Field of string | Got of string

type reached = { root : Ownership_paths.tracked; shape : Kava_types.shape option }

type visiting = { numbers : int list; container : Ownership_paths.container; shape : Kava_types.shape option }

val is_value : Kava_types.shape option -> bool

val reached_shape : Kava_types.shape option -> reach -> Kava_types.shape option

val are_items_values : Kava_types.shape option -> bool

val held : Ast.expression -> Ownership_paths.flow -> reached option

val part : Ast.expression -> Ownership_paths.flow -> (reached * reach) option

val spine_child : Ast.expression -> Ast.expression option

type reaching = { held : reached option; part : (reached * reach) option; place : Lexer.source_position option }

val reaching : Ast.expression -> below:reaching option -> Ownership_paths.flow -> reaching

val part_kept : Ownership_paths.tracked -> reach -> string

val is_part_method : string -> bool

val is_changing_method : string -> bool

val change_met : receiver:Ast.expression -> change:string -> at:Lexer.source_position -> Ownership_paths.flow -> unit

val method_change_met : Ast.expression -> receiver:reaching -> Ownership_paths.flow -> unit

val take_met : callee:Ast.expression -> call_at:Lexer.source_position -> Ownership_paths.flow -> unit

val visiting : callee:Ast.expression -> receiver:reaching -> count:int -> visiting option
