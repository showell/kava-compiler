(* Cut over from the transpiler's output for js/roc/ClassDesugaring.roc at commit
   18dec86; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

(* Classes become plain functions as they are parsed, so nothing after the
   parser meets a class. A class `C` becomes three `let` declarators: `#methods
   C`, the methods table (the parent's methods spread in, then C's own, then
   each `super.m` it calls under its super key); `#construct C`, the
   constructor taking `this` first; and `C` itself, the function that makes
   an instance and runs the constructor on it. Static methods become
   `C.name` declarators, inherited ones bound to the parent's. Every class
   refusal's text lives here. *)

module String_set = Set.Make (String)

(* A class's constructor: the one written, or the default. *)
type constructor_kind = Default | Written of Ast.function_definition

(* A class's members: the constructor, and the methods and static methods,
   each with its name. *)
type class_body = { constructor : constructor_kind; methods : (string * Ast.function_definition) list; statics : (string * Ast.function_definition) list; supers : string list }

(* Every class refusal: its tag, and below, its text. *)
type class_refusal =
  | Two_classes_named of string
  | Extends_other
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

(* The desugared names, each built here and nowhere else. A `#` or a `.`
   never appears in a name the parser reads, so none meets a program's own. *)

(* The constructor of class [class_name], taking `this` first. *)
let construct_name class_name = "#construct " ^ class_name

(* Whether [name] is a constructor's ([construct_name]'s). *)
let is_construct_name name : bool = String.starts_with ~prefix:"#construct " name

(* The methods table of class [class_name]. *)
let methods_name class_name = "#methods " ^ class_name

(* The parent class of class [class_name], bound for `instanceof`. *)
let extends_name class_name = "#extends " ^ class_name

(* The static method [key] of class [class_name]. *)
let static_name class_name key = class_name ^ "." ^ key

(* Whether [name] is a static method's ([static_name]'s). *)
let is_static_name name : bool = String.contains name '.'

type class_desugared = { parsed_class : Parser_basics.parsed_class; declarators : Ast.declarator list }

let class_refusal refusal =
  match refusal with
  | Two_classes_named name -> "unsupported: two classes named `" ^ name ^ "`"
  | Extends_other -> "unsupported: `extends` of anything but a class declared above"
  | Never_ends -> "a class that never ends (expected `}`)"
  | Two_constructors -> "SyntaxError: A class may only have one constructor"
  | Two_statics name -> "unsupported: two static methods named `" ^ name ^ "`"
  | Accessors -> Parser_basics.refusal_text Accessors
  | Fields -> "unsupported: class fields (set them on `this` in the constructor)"
  | Private -> "unsupported: private fields and methods (`#`)"
  | Computed_names -> "unsupported: computed method names"
  | Generators -> Parser_basics.refusal_text Generators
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

let class_refused parser refusal : ('a, Lexer.fault) result = Error (Parser_basics.fault_here parser (class_refusal refusal))

(* Every class's name, in order, read from the tokens before the parse (a
   name after `class`), so a use before the declaration is known; a name
   declared twice is refused. *)
let declared_class_names (tokens : Lexer.token list) : (string list, Lexer.fault) result =
  (* [names] newest first; [after_class] whether the token before was `class`. *)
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

(* A class's parent: `extends` a class declared above, or none. *)
let class_parent (parser : Parser_basics.state) : (Parser_basics.parent * Parser_basics.state, Lexer.fault) result =
  if Parser_basics.is_word parser "extends" then
    let onward = Parser_basics.next_state parser in
    match (Parser_basics.current_token onward).kind with
    | Name text -> (
      match List.find_opt (fun (parsed : Parser_basics.parsed_class) -> parsed.name = text) parser.classes with
      | Some parent -> Ok (Extends parent, Parser_basics.next_state onward)
      | None -> class_refused onward Extends_other)
    | _ -> class_refused onward Extends_other
  else Ok (Base, parser)

(* A method's name, or the refusal of what stands where one should. *)
let method_key parser : (string, Lexer.fault) result =
  let after = Parser_basics.next_token parser in
  let refuse refusal = class_refused parser refusal in
  let ends_a_field = match after.kind with Punct ("=" | ";" | "}") -> true | _ -> false in
  match (Parser_basics.current_token parser).kind with
  | Name text when after.kind = Punct "(" -> Ok text
  | Name ("get" | "set" | "async") -> refuse Accessors
  | Name _ ->
    if ends_a_field || after.before = New_line then refuse Fields
    else Error (Parser_basics.fault_here (Parser_basics.next_state parser) "expected `(` after a method's name")
  | Punct "#" -> refuse Private
  | Punct "[" -> refuse Computed_names
  | Punct "*" -> refuse Generators
  | Punct "{" -> refuse Static_blocks
  | Text _ | Number _ -> refuse Named_by_literal
  | other -> Error (Parser_basics.fault_here parser ("expected a method's name, found " ^ Parser_basics.token_text other))

(* A statement that is the constructor's `super(...)` call. *)
let is_super_statement (listed : Ast.statement) : bool =
  match listed with Expression (Call (Name (called, _, _), _, _)) -> is_construct_name called | _ -> false

let rec returns_a_value (statements : Ast.statement list) = List.exists statement_returns_a_value statements

and statement_returns_a_value (listed : Ast.statement) =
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
  | Switch switched -> switched.cases |> List.exists (fun (case : Ast.case) -> returns_a_value case.statements)
  | Labelled (_, inner) -> statement_returns_a_value inner
  | _ -> false

(* A written constructor's checks: it returns no value, and a derived
   class's calls `super(...)` as a statement of its own. *)
let constructor_checked ~(definition : Ast.function_definition) ~(made : Parser_basics.class_code) ~refused_at : (unit, Lexer.fault) result =
  if returns_a_value definition.statements then class_refused refused_at Returns_value
  else
    match made.parent with
    | Base -> Ok ()
    | Extends _ ->
      if not made.super_called then class_refused refused_at Super_missing
      else if not (List.exists is_super_statement definition.statements) then class_refused refused_at Nested_super
      else Ok ()

(* The key a parent's method is copied under in the child's methods table,
   for `super.method`. It starts with `þ` (U+00FE), which no JavaScript name
   the parser reads can start with, so no own method meets it. *)
let super_key parent method_name = "\195\190super " ^ parent ^ " " ^ method_name

(* `super.method` in a method: `this` read at the method's super key. *)
let super_method (parser : Parser_basics.state) ~(code : Parser_basics.class_code) ~(parent : Parser_basics.parsed_class) :
    (Ast.expression * Parser_basics.state, Lexer.fault) result =
  let site = Parser_basics.current_position parser in
  Result.bind (Parser_basics.property_name (Parser_basics.next_state (Parser_basics.next_state parser))) (fun (method_name, after) ->
      if List.mem method_name parent.methods then
        let named = { code with supers = code.supers @ [ method_name ] } in
        let receiver = Ast.Name ("this", Unresolved, site) in
        Ok (Ast.Member (receiver, super_key parent.name method_name, site), { after with Parser_basics.receiver = In_method named })
      else class_refused parser (Super_method_unknown method_name))

(* `this`: marked used in a constructor, read in a method, refused elsewhere. *)
let this_expression (parser : Parser_basics.state) : (Ast.expression * Parser_basics.state, Lexer.fault) result =
  let this = Ast.Name ("this", Unresolved, Parser_basics.current_position parser) in
  let after = Parser_basics.next_state parser in
  match parser.receiver with
  | Constructing code -> Ok (this, { after with receiver = Constructing { code with this_used = true } })
  | In_method _ -> Ok (this, after)
  | In_static -> class_refused parser This_in_static
  | Outside_class -> class_refused parser This_outside

(* The items of [items], in order, each once. *)
let distinct items =
  let kept, _ = List.fold_left (fun (kept, seen) each -> if String_set.mem each seen then (kept, seen) else (each :: kept, String_set.add each seen)) ([], String_set.empty) items in
  List.rev kept

(* A class declaration as plain functions (the module's header says which). *)
let class_desugared ~name ~(parent : Parser_basics.parent) ~(body : class_body) ~position : class_desugared =
  let named text = Ast.Name (text, Unresolved, position) in
  let bound text = Ast.Leaf (To_name (text, Unresolved, position)) in
  let declared text init : Ast.declarator = { pattern = bound text; init = Some init; position = position } in
  let this = named "this" in
  let inherited : Parser_basics.parsed_class =
    match parent with Extends parent_class -> parent_class | Base -> { name = ""; lineage = []; methods = []; statics = [] }
  in
  let supers = distinct body.supers in
  let passed_on = Ast.Patterned { items = []; rest = Some (bound "#arguments") } in
  let constructor : Ast.function_definition =
    match body.constructor with
    | Written written -> written
    | Default -> (
      let plain : Ast.function_definition =
        { name = None; parameters = { names = []; binding = Plain }; locals = []; statements = [];
          captures = false; form = Ordinary; position = position }
      in
      match parent with
      | Base -> plain
      | Extends parent_class ->
        let forwarded = Ast.Call (named (construct_name parent_class.name), [ Ast.Single this; Spread (named "#arguments", position) ], position) in
        { plain with parameters = { names = [ "#arguments" ]; binding = passed_on }; locals = [ "#arguments" ];
          statements = [ Ast.Expression forwarded ] })
  in
  (* A function taking `this` first: its parameters, its pattern's items and its locals. *)
  let with_this (definition : Ast.function_definition) : Ast.function_definition =
    let instance_parameter : Ast.defaulted_pattern = { pattern = bound "this"; default = None } in
    let binding : Ast.parameter_binding =
      match definition.parameters.binding with
      | Plain -> Plain
      | Patterned { items; rest } -> Patterned { items = instance_parameter :: items; rest }
    in
    { definition with
      parameters = { names = "this" :: definition.parameters.names; binding };
      locals = "this" :: definition.locals }
  in
  let inherited_parts, super_parts =
    match parent with
    | Extends parent_class ->
      let parents = named (methods_name parent_class.name) in
      ( [ Ast.Object_spread (parents, position) ],
        List.map (fun method_name -> Ast.Field { key = super_key parent_class.name method_name; value = Member (parents, method_name, position) }) supers )
    | Base -> ([], [])
  in
  let own_parts =
    List.rev
      (List.fold_left
         (fun parts (method_name, method_definition) ->
           Ast.Field { key = method_name; value = Function { (with_this method_definition) with form = Method } } :: parts)
         [] body.methods)
  in
  let methods_table = Ast.Object_lit ((inherited_parts @ own_parts @ super_parts)) in
  let construct = { (with_this constructor) with name = None } in
  let parameters, binding, forwarded =
    match constructor.parameters.binding with
    | Plain ->
      ( constructor.parameters.names,
        Ast.Plain,
        List.rev (List.fold_left (fun forwarded parameter -> Ast.Single (named parameter) :: forwarded) [] constructor.parameters.names) )
    | Patterned _ -> ([ "#arguments" ], passed_on, [ Ast.Spread (named "#arguments", position) ])
  in
  let lineage = name :: inherited.lineage in
  let constructs = Ast.Call (named (construct_name name), (Ast.Single this :: forwarded), position) in
  let own_table = named (methods_name name) in
  let maker : Ast.function_definition =
    { name = Some name;
      parameters = { names = parameters; binding };
      locals = parameters @ [ "this" ];
      statements =
        [ Ast.Declare (Const, [ declared "this" (Instance (lineage, own_table)) ]); Expression constructs; Return this ];
      captures = false;
      form = Makes_instances;
      position = position }
  in
  let static_names = List.map fst body.statics in
  let statics = body.statics |> List.map (fun (method_name, method_definition) -> declared (static_name name method_name) (Function method_definition)) in
  let kept_statics = List.filter (fun each -> not (List.mem each static_names)) inherited.statics in
  let inherited_statics = kept_statics |> List.map (fun each -> declared (static_name name each) (named (static_name inherited.name each))) in
  let extends = match parent with Extends parent_class -> [ declared (extends_name name) (named parent_class.name) ] | Base -> [] in
  (* The methods an instance has: the parent's, then each new own one. *)
  let methods =
    List.fold_left
      (fun methods each -> if List.mem each methods then methods else methods @ [ each ])
      inherited.methods
      (List.map fst body.methods)
  in
  let functions = [ declared (methods_name name) methods_table; declared (construct_name name) (Function construct); declared name (Function maker) ] in
  { parsed_class = { name; lineage; methods; statics = static_names @ kept_statics };
    declarators = extends @ functions @ statics @ inherited_statics }

(* A member read: a class's static method by its declared name, any other
   as a member. *)
let member_read (parser : Parser_basics.state) ~receiver ~key ~position : Ast.expression =
  let static_name =
    match receiver with
    | Ast.Name (class_name, _, _) when List.mem class_name parser.class_names -> (
      match List.find_opt (fun (parsed : Parser_basics.parsed_class) -> parsed.name = class_name) parser.classes with
      | Some parsed when List.mem key parsed.statics -> Some (static_name class_name key)
      | _ -> None)
    | _ -> None
  in
  match static_name with Some name -> Ast.Name (name, Unresolved, position) | None -> Ast.Member (receiver, key, position)
