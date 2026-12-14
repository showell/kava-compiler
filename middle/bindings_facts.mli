(* What the bindings walk gives the rules: each variable's origin and
   writes, by its binding (F7), and the side lists the static rules read,
   each in the walk's pre-order, since a rule reports its first entry.
   Roc oracle: KavaBindings' types (kava/roc/KavaBindings.roc:18-303). U4
   writes the fields U4's rules and U5 read; the cost check's (stores,
   holds, loops, shapes, bounds) are U6's, written against its oracle. A
   place is a position, never a bare line (the design's 2.2). *)

type position = Lexer.source_position

(* Where a variable comes from: a function's parameter, a `function
   name(...)` declaration's name, or a local, any other name a scope
   declares (KavaBindings' `origin` and `declarations` folded). *)
type origin = Parameter | Local | Declared_function

(* The kind of scope a binding is declared in: the program's own, a
   function's (its parameters and its body's top level share one scope),
   or a block's (a block, a loop's head, a switch's cases, a catch
   clause's binding). Two rules read it: the early calls rule's reads of
   the program's own variables, and the block functions rule. *)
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
   pattern's target): to a global's prototype, to a member of a global
   whose members are builtins (its key, if a constant names it), or to a
   named property of a receiver whose kind may be known. *)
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

(* A `function name(...)` declaration: its name, its function's place, and
   the binding its name declares (none for a name Resolve leaves global). *)
type function_declared = { name : string; position : position; binding : Binding.t option }

(* A set of names, read-only. *)
module Names : Set.S with type elt = string

(* Each variable's origin and writes, by its binding, read-only: a copy of
   the walk's working arrays, made once when the walk ends. *)
type variables

(* How many bindings the program has: every binding is below it. *)
val binding_count : variables -> int

(* A binding's origin, or None for an id no scope declared (a gap, F7). *)
val variable_origin : variables -> Binding.t -> origin option

(* A binding's writes, in walk order. *)
val variable_writes : variables -> Binding.t -> assigned list

(* The kind of scope a binding is declared in, or None for a gap. *)
val variable_scope : variables -> Binding.t -> scope_kind option

(* The variables from the walk's arrays, indexed by Binding.to_int; they
   are copied, so the walk's own arrays never reach a reader. *)
val variables_copied : origin option array -> assigned list array -> scope_kind option array -> variables

(* The binding each Written name occurrence the tree reads or writes stands
   for, by the name's byte offset: a Name, an assignment's target or a
   pattern's name, as the Roc's `at` places them (KavaBindings.place_name).
   A global's name has none, nor has a function's declared name or a plain
   parameter, which the Roc doesn't place either. Read-only. *)
type names

(* The binding of the name occurrence at a byte offset, if it has one. *)
val name_binding : names -> int -> Binding.t option

(* The names from the walk's table; it is copied, as the variables are. *)
val names_copied : (int, Binding.t) Hashtbl.t -> names

type t = {
  variables : variables;
  defaults : defaulted list;
  math_uses : math_use list;
  builtin_calls : builtin_call list;
  member_writes : member_write list;
  search_names : position list;  (* each use of the global `indexOfFrom` *)
  written_methods : Names.t;  (* each key an object literal gives a function *)
  reflective_uses : reflective_use list;
  names : names;
  declared_functions : function_declared list;  (* in the walk's pre-order *)
}
