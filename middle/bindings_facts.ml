(* The bindings walk's facts: types only (bindings_facts.mli says each). *)

type position = Lexer.source_position

(* Where a variable comes from: a function's parameter, a local, or a
   `function name(...)` declaration's name (KavaBindings' `origin` and
   `declarations` folded). *)
type origin = Parameter | Local | Declared_function

type scope_kind = Program_scope | Function_scope | Block_scope

(* How a write gives its value: plainly (`=`, a declaration's, `&&=`,
   `||=`, `??=`), by a compound assignment, by a step (`++`, `--`), by a
   destructuring, or as a `for ... of`'s item. The Roc's Mixed(.., why)
   and its test of the why's prefix become these variants. *)
type assigned =
  | Given of Ast.expression
  | Combined of { operator : Ast.binary_operator; position : position }
  | Stepped of { step : Ast.step; position : position }
  | Destructured of position
  | Item_of of position

(* A method call's receiver, as far as its kind can be known: an array or a
   string written out, a variable of the program, or anything else. *)
type receiver = Array_written | Text_written | Of_variable of Binding.t | Unread

(* A call kava may judge by its callee's name: a method of any receiver but
   a global's, a member of `Math`, or a global function. *)
type callee = Method_named of { method_name : string; receiver : receiver; spelled : Coercions.spelling } | Math_named of string | Global_named of string

(* A call of a builtin by its name: its place (its `(`'s), its callee's (the
   name's, or the member's `.`), its arguments' count, and whether one is a
   spread. *)
type builtin_call = { position : position; callee_position : position; callee : callee; argument_count : int; has_spread : bool }

(* A write to a property, at its assignment's place (a pattern's, for a
   pattern's target): to a global's prototype, or to a named property of a
   receiver whose kind may be known. *)
type written_property = Of_prototype of string | Of_builtin_global of { name : string; key : string option } | Property_of of { key : string; receiver : receiver }

type member_write = { position : position; written : written_property }

(* The function a parameter's default belongs to: named, a class's
   constructor (known when the walk meets it: no rewrite), or neither. *)
type function_name = Named of string | Constructor_of of string | Unnamed

(* A default value kava refuses: any parameter's, with its name if it has
   one; or a pattern's that is no literal. *)
type default_owner = Parameter_default of { function_name : function_name; parameter : string option } | Pattern_default

type defaulted = { position : position; owner : default_owner }

(* A use of the global `Math`: a member read `Math.<name>`, or any other. *)
type math_reading = Read of string | Other

type math_use = { position : position; reading : math_reading }

(* A spelling that reaches past the builtins' rules, which kava refuses
   until a program proves a need for it: a member key `__proto__` (an
   object's prototype); the names `globalThis` (every builtin by another
   name), `Reflect` (properties by a call) and `Function` (functions made
   from text); and a member of the global `Object` its allow-list
   (Builtin_table.object_members) doesn't hold, `assign` (properties
   written by a call) or any other, by its name. *)
type reflective = Prototype_key | Global_object | Reflect_object | Function_maker | Object_assign | Object_member of string

type reflective_use = { position : position; reached : reflective }

type function_declared = { name : string; position : position; binding : Binding.t option }

module Names = Set.Make (String)

type variables = { origins : origin option array; writes : assigned list array; scopes : scope_kind option array }

let binding_count variables = Array.length variables.origins
let variable_origin variables binding = variables.origins.(Binding.to_int binding)
let variable_writes variables binding = variables.writes.(Binding.to_int binding)
let variable_scope variables binding = variables.scopes.(Binding.to_int binding)
let variables_copied origins writes scopes = { origins = Array.copy origins; writes = Array.copy writes; scopes = Array.copy scopes }

type names = (int, Binding.t) Hashtbl.t

let name_binding names offset = Hashtbl.find_opt names offset
let names_copied names = Hashtbl.copy names

type t = {
  variables : variables;
  defaults : defaulted list;
  math_uses : math_use list;
  builtin_calls : builtin_call list;
  member_writes : member_write list;
  search_names : position list;
  written_methods : Names.t;
  reflective_uses : reflective_use list;
  names : names;
  declared_functions : function_declared list;
}
