type position = Lexer.source_position

type origin = Parameter | Local | Declared_function

type scope_kind = Program_scope | Function_scope | Block_scope

type assigned =
  | Given of Ast.expression
  | Combined of { operator : Ast.binary_operator; position : position }
  | Stepped of { step : Ast.step; position : position }
  | Destructured of position
  | Item_of of position

type receiver = Array_written | Text_written | Of_variable of Binding.t | Unread

type callee = Method_named of { method_name : string; receiver : receiver; spelled : Coercions.spelling } | Math_named of string | Global_named of string

type builtin_call = { position : position; callee_position : position; callee : callee; argument_count : int; has_spread : bool }

type written_property = Of_prototype of string | Of_builtin_global of { name : string; key : string option } | Property_of of { key : string; receiver : receiver }

type member_write = { position : position; written : written_property }

type function_name = Named of string | Constructor_of of string | Unnamed

type default_owner = Parameter_default of { function_name : function_name; parameter : string option } | Pattern_default

type defaulted = { position : position; owner : default_owner }

type math_reading = Read of string | Other

type math_use = { position : position; reading : math_reading }

type reflective = Prototype_key | Global_object | Reflect_object | Function_maker | Object_assign | Object_member of string | Console_object

type reflective_use = { position : position; reached : reflective }

type function_declared = { name : string; position : position; binding : Binding.t option }

module Names : Set.S with type elt = string

type variables

val binding_count : variables -> int

val variable_origin : variables -> Binding.t -> origin option

val variable_writes : variables -> Binding.t -> assigned list

val variable_scope : variables -> Binding.t -> scope_kind option

val variables_copied : origin option array -> assigned list array -> scope_kind option array -> variables

type names

val name_binding : names -> int -> Binding.t option

val names_copied : (int, Binding.t) Hashtbl.t -> names

type t = {
  variables : variables;
  defaults : defaulted list;
  math_uses : math_use list;
  builtin_calls : builtin_call list;
  member_writes : member_write list;
  called_only : (string * position) list;
  written_methods : Names.t;
  reflective_uses : reflective_use list;
  names : names;
  declared_functions : function_declared list;
}
