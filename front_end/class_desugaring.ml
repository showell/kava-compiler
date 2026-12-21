module String_set = Set.Make (String)

type parsed_class = { name : string; lineage : string list; methods : String_set.t; statics : string list }

type parent = Base | Extends of parsed_class

type class_code = { parent : parent; this_used : bool; super_called : bool; supers : string list }

type constructor_kind = Default | Declared of Ast.js_function_definition

type class_body = { constructor : constructor_kind; methods : (string * Ast.js_function_definition) list; statics : (string * Ast.js_function_definition) list; supers : string list }

type class_refusal =
  | Two_classes_named of string
  | Extends_other
  | Extends_out_of_scope of string
  | Never_ends
  | Two_constructors
  | Two_statics of string
  | Accessors
  | Fields
  | Private
  | Computed_names
  | Generators
  | Static_blocks
  | Named_by_literal
  | Returns_value
  | Super_missing
  | Nested_super
  | Super_method_in_constructor
  | Super_twice
  | This_before_super
  | Super_method_unknown of string
  | Super_in_static
  | Super_unexpected
  | This_in_static
  | This_outside
  | Assigns_class of string
  | Assigns_static
  | Instanceof_other

let constructor_name class_name = "#construct " ^ class_name

let is_constructor_name name : bool = String.starts_with ~prefix:"#construct " name

let constructed_class name = if is_constructor_name name then Some (String.sub name 11 (String.length name - 11)) else None

let methods_name class_name = "#methods " ^ class_name

let extends_name class_name = "#extends " ^ class_name

let static_name class_name key = class_name ^ "." ^ key

let is_static_name name : bool = String.contains name '.'

type class_method = { method_name : string; method_number : Ast.function_number; is_static : bool }

type class_entry = {
  class_name : string;
  parent_name : string option;
  own_methods : class_method list;
  constructor_number : Ast.function_number;
  maker_number : Ast.function_number;
  declarator_positions : Lexer.source_position list;
}

module Offset_map = Map.Make (Int)

type class_table = class_entry Offset_map.t

let empty_class_table : class_table = Offset_map.empty

let class_added (table : class_table) ~(keyword : Lexer.source_position) (entry : class_entry) : class_table =
  if keyword.origin <> Written then invalid_arg "Class_desugaring.class_added: a class keyword's position is Written";
  if Offset_map.mem keyword.offset table then invalid_arg "Class_desugaring.class_added: two classes at one keyword offset";
  Offset_map.add keyword.offset entry table

type class_desugared = { parsed_class : parsed_class; entry : class_entry; declarators : Ast.js_declarator list; next_number : Ast.function_number }

let class_refusal refusal =
  match refusal with
  | Two_classes_named name -> "unsupported: two classes named `" ^ name ^ "`"
  | Extends_other -> "unsupported: `extends` of anything but a class declared above"
  | Extends_out_of_scope name -> "unsupported: `extends " ^ name ^ "`, a class declared in a block, a switch or a function that has ended (declare it in this scope or one around it)"
  | Never_ends -> "a class that never ends (expected `}`)"
  | Two_constructors -> "SyntaxError: A class may only have one constructor"
  | Two_statics name -> "unsupported: two static methods named `" ^ name ^ "`"
  | Accessors -> Shared_refusal.refusal_text Accessors
  | Fields -> "unsupported: class fields (set them on `this` in the constructor)"
  | Private -> "unsupported: private fields and methods (`#`)"
  | Computed_names -> "unsupported: computed method names"
  | Generators -> Shared_refusal.refusal_text Generators
  | Static_blocks -> "unsupported: static blocks"
  | Named_by_literal -> "unsupported: a method named by anything but a name"
  | Returns_value -> "unsupported: a constructor that returns a value"
  | Super_missing -> "unsupported: a derived class's constructor without `super(...)`"
  | Nested_super -> "unsupported: `super(...)` inside a block or an expression"
  | Super_method_in_constructor -> "unsupported: `super.method` in a constructor"
  | Super_twice -> "unsupported: `super(...)` called twice"
  | This_before_super -> "unsupported: `this` before `super(...)`"
  | Super_method_unknown method_name -> "unsupported: `super." ^ method_name ^ "`, which no parent class has"
  | Super_in_static -> "unsupported: `super` in a static method"
  | Super_unexpected -> "SyntaxError: 'super' keyword unexpected here"
  | This_in_static -> "unsupported: `this` in a static method"
  | This_outside -> "unsupported: `this` outside a class's constructor and methods"
  | Assigns_class name -> "unsupported: assigning to `" ^ name ^ "`, a class's name"
  | Assigns_static -> "unsupported: assigning to a class's static method or to `super`'s"
  | Instanceof_other -> "unsupported: `instanceof` of anything but a class's name"

let declared_class_names (tokens : Lexer.token list) : (string list, Lexer.fault) result =
  let rec more names seen ~after_class (tokens : Lexer.token list) =
    match tokens with
    | [] -> Ok (List.rev names)
    | current :: rest -> (
      let after_class_now = match current.kind with Name "class" -> true | _ -> false in
      match current.kind with
      | Name text when after_class ->
        if String_set.mem text seen then Error ({ why = class_refusal (Two_classes_named text); position = current.position } : Lexer.fault)
        else more (text :: names) (String_set.add text seen) ~after_class:after_class_now rest
      | _ -> more names seen ~after_class:after_class_now rest)
  in
  more [] String_set.empty ~after_class:false tokens

let is_super_statement (listed : Ast.js_statement) : bool =
  match listed with Expression (Call { callee = Name (called, _, _); _ }) -> is_constructor_name called | _ -> false

let rec returns_a_value (statements : Ast.js_statement list) = List.exists statement_returns_a_value statements

and statement_returns_a_value (listed : Ast.js_statement) =
  match listed with
  | Return Undefined -> false
  | Return _ -> true
  | If (_, yes, no) -> statement_returns_a_value yes || statement_returns_a_value no
  | While loop -> statement_returns_a_value loop.body
  | For loop -> statement_returns_a_value loop.body
  | For_of loop -> statement_returns_a_value loop.body
  | Block_statement inner -> returns_a_value inner.statements
  | Try tried ->
    let caught = match tried.handler with Some clause -> returns_a_value clause.body.statements | None -> false in
    let finally = match tried.finalizer with Some final_block -> returns_a_value final_block.statements | None -> false in
    returns_a_value tried.block.statements || caught || finally
  | Switch switched -> switched.cases |> List.exists (fun (case : Ast.js_case) -> returns_a_value case.statements)
  | Labelled (_, inner) -> statement_returns_a_value inner
  | _ -> false

let constructor_refusal ~(definition : Ast.js_function_definition) ~(made : class_code) : class_refusal option =
  if returns_a_value definition.statements then Some Returns_value
  else
    match made.parent with
    | Base -> None
    | Extends _ ->
      if not made.super_called then Some Super_missing
      else if not (List.exists is_super_statement definition.statements) then Some Nested_super
      else None

let super_key parent method_name = "\195\190super " ^ parent ^ " " ^ method_name

let super_method key = match String.split_on_char ' ' key with [ "\195\190super"; _; method_name ] -> Some method_name | _ -> None

let desugared (position : Lexer.source_position) : Lexer.source_position = { position with origin = Desugared }

let super_member ~parent_name ~method_name ~position ~(span : Ast.span) : Ast.js_expression =
  let position = desugared position in
  Ast.Member { receiver = Ast.Name ("this", Unresolved, position); key = super_key parent_name method_name; position; span }

let distinct items =
  let kept, _ = List.fold_left (fun (kept, seen) each -> if String_set.mem each seen then (kept, seen) else (each :: kept, String_set.add each seen)) ([], String_set.empty) items in
  List.rev kept

let class_desugared ~name ~(parent : parent) ~(body : class_body) ~position ~(span : Ast.span) ~(next_number : Ast.function_number) : class_desugared =
  let position = desugared position in
  let parameter_named name : Ast.parameter_name = { name; position } in
  let named text = Ast.Name (text, Unresolved, position) in
  let bound text = Ast.Leaf (To_name (text, Unresolved, position)) in
  let declared text init : Ast.js_declarator = { pattern = bound text; init = Some init; position = position } in
  let this = named "this" in
  let inherited : parsed_class =
    match parent with Extends parent_class -> parent_class | Base -> { name = ""; lineage = []; methods = String_set.empty; statics = [] }
  in
  let supers = distinct body.supers in
  let passed_on = Ast.Patterned { items = []; rest = Some (bound "#arguments") } in
  let constructor : Ast.js_function_definition =
    match body.constructor with
    | Declared declared -> declared
    | Default -> (
      let plain : Ast.js_function_definition =
        { name = None; parameters = { names = []; binding = Plain }; locals = []; base = Binding.unminted; statements = [];
          captures = false; form = Ordinary; position = position; number = next_number }
      in
      match parent with
      | Base -> plain
      | Extends parent_class ->
        let forwarded = Ast.Call { callee = named (constructor_name parent_class.name); arguments = [ Ast.Single this; Spread (named "#arguments", position) ]; position; span } in
        { plain with parameters = { names = [ parameter_named "#arguments" ]; binding = passed_on }; locals = [ "#arguments" ];
          statements = [ Ast.Expression forwarded ] })
  in
  let with_this (definition : Ast.js_function_definition) : Ast.js_function_definition =
    let instance_parameter : Ast.js_defaulted_pattern = { pattern = bound "this"; default = None } in
    let binding : Ast.js_parameter_binding =
      match definition.parameters.binding with
      | Plain -> Plain
      | Patterned { items; rest } -> Patterned { items = instance_parameter :: items; rest }
    in
    { definition with
      parameters = { names = parameter_named "this" :: definition.parameters.names; binding };
      locals = "this" :: definition.locals }
  in
  let inherited_parts, super_parts =
    match parent with
    | Extends parent_class ->
      let parents = named (methods_name parent_class.name) in
      ( [ Ast.Object_spread (parents, position) ],
        Long_lists.map (fun method_name -> Ast.Field { key = super_key parent_class.name method_name; value = Member { receiver = parents; key = method_name; position; span } }) supers )
    | Base -> ([], [])
  in
  let own_parts =
    List.rev
      (List.fold_left
         (fun parts (method_name, method_definition) ->
           Ast.Field { key = method_name; value = Function { (with_this method_definition) with form = Method } } :: parts)
         [] body.methods)
  in
  let methods_table = Ast.Object_lit (Long_lists.append inherited_parts (Long_lists.append own_parts super_parts), position) in
  let construct = { (with_this constructor) with name = None } in
  let parameters, binding, forwarded =
    match constructor.parameters.binding with
    | Plain ->
      ( Long_lists.map (fun (parameter : Ast.parameter_name) -> parameter_named parameter.name) constructor.parameters.names,
        Ast.Plain,
        List.rev (List.fold_left (fun forwarded (parameter : Ast.parameter_name) -> Ast.Single (named parameter.name) :: forwarded) [] constructor.parameters.names) )
    | Patterned _ -> ([ parameter_named "#arguments" ], passed_on, [ Ast.Spread (named "#arguments", position) ])
  in
  let maker_number = match body.constructor with Default -> next_number + 1 | Declared _ -> next_number in
  let lineage = name :: inherited.lineage in
  let constructs = Ast.Call { callee = named (constructor_name name); arguments = Ast.Single this :: forwarded; position; span } in
  let own_table = named (methods_name name) in
  let maker : Ast.js_function_definition =
    { name = Some name;
      parameters = { names = parameters; binding };
      locals = Long_lists.append (Long_lists.map (fun (parameter : Ast.parameter_name) -> parameter.name) parameters) [ "this" ];
      base = Binding.unminted;
      statements =
        [ Ast.Declare (Const, [ declared "this" (Instance (lineage, own_table)) ]); Expression constructs; Return this ];
      captures = false;
      form = Makes_instances;
      position = position;
      number = maker_number }
  in
  let static_names = Long_lists.map fst body.statics in
  let statics = body.statics |> Long_lists.map (fun (method_name, method_definition) -> declared (static_name name method_name) (Function method_definition)) in
  let kept_statics = List.filter (fun each -> not (List.mem each static_names)) inherited.statics in
  let inherited_statics = kept_statics |> Long_lists.map (fun each -> declared (static_name name each) (named (static_name inherited.name each))) in
  let extends = match parent with Extends parent_class -> [ declared (extends_name name) (named parent_class.name) ] | Base -> [] in
  let methods = List.fold_left (fun methods (each, _) -> String_set.add each methods) inherited.methods body.methods in
  let functions = [ declared (methods_name name) methods_table; declared (constructor_name name) (Function construct); declared name (Function maker) ] in
  let declarators = Long_lists.append extends (Long_lists.append functions (Long_lists.append statics inherited_statics)) in
  let own_method ~is_static ((method_name, definition) : string * Ast.js_function_definition) = { method_name; method_number = definition.number; is_static } in
  let entry =
    { class_name = name;
      parent_name = (match parent with Extends parent_class -> Some parent_class.name | Base -> None);
      own_methods = Long_lists.append (Long_lists.map (own_method ~is_static:false) body.methods) (Long_lists.map (own_method ~is_static:true) body.statics);
      constructor_number = construct.number;
      maker_number;
      declarator_positions = Long_lists.map (fun (declarator : Ast.js_declarator) -> declarator.position) declarators }
  in
  { parsed_class = { name; lineage; methods; statics = Long_lists.append static_names kept_statics };
    entry;
    declarators;
    next_number = maker_number + 1 }
