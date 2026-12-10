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

open Roc
module String_set = Set.Make (String)

(* A class's constructor: the one written, or the default. *)
type constructor_kind = Default | Written of Ast.function_definition

type class_body = { constructor : constructor_kind; methods : Ast.function_definition list; statics : Ast.function_definition list; supers : string list }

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
  | No_super
  | Nested_super
  | Super_method_in_constructor
  | Super_twice
  | This_before_super
  | No_such_super of string
  | Super_in_static
  | Super_unexpected
  | This_in_static
  | This_outside
  | Assigns_class of string
  | Assigns_static
  | Instanceof_other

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
  | No_super -> "unsupported: a derived class's constructor without `super(...)`"
  | Nested_super -> "unsupported: `super(...)` inside a block or an expression"
  | Super_method_in_constructor -> "unsupported: `super.method` in a constructor"
  | Super_twice -> "unsupported: `super(...)` called twice"
  | This_before_super -> "unsupported: `this` before `super(...)`"
  | No_such_super method_name -> "unsupported: `super." ^ method_name ^ "`, which no parent class has"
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
let class_names_in (tokens : Lexer.token Rlist.t) : (string list, Lexer.fault) result =
  let step found (current : Lexer.token) =
    match found with
    | Error _ -> found
    | Ok (names, seen, after_class) ->
      let after_class_now = match current.kind with Name "class" -> true | _ -> false in
      (match current.kind with
       | Name text when after_class ->
         if String_set.mem text seen then Error ({ why = class_refusal (Two_classes_named text); position = current.position } : Lexer.fault)
         else Ok (text :: names, String_set.add text seen, after_class_now)
       | _ -> Ok (names, seen, after_class_now))
  in
  Result.map (fun (names, _, _) -> List.rev names) (Rlist.fold_left step (Ok ([], String_set.empty, false)) tokens)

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
let is_super_statement (listed : Ast.statement) =
  match listed with Expression (Call (Name (called, _, _), _, _)) -> String.starts_with ~prefix:"#construct " called | _ -> false

let rec returns_a_value (statements : Ast.statement list) = List.exists statement_returns_a_value statements

and statement_returns_a_value (listed : Ast.statement) =
  match listed with
  | Return Undefined -> false
  | Return _ -> true
  | If (_, yes, no) -> statement_returns_a_value yes || statement_returns_a_value no
  | While loop -> statement_returns_a_value loop.while_body
  | For loop -> statement_returns_a_value loop.for_body
  | For_of loop -> statement_returns_a_value loop.for_of_body
  | Block_statement inner -> returns_a_value inner.block_statements
  | Try tried ->
    let caught = match tried.handler with Caught clause -> returns_a_value clause.catch_body.block_statements | Uncaught -> false in
    let finally = match tried.finalizer with Finally final_block -> returns_a_value final_block.block_statements | No_finally -> false in
    returns_a_value tried.block.block_statements || caught || finally
  | Switch switched -> switched.switch_cases |> List.exists (fun (case : Ast.case) -> returns_a_value case.case_statements)
  | Labelled (_, inner) -> statement_returns_a_value inner
  | _ -> false

(* A written constructor's checks: it returns no value, and a derived
   class's calls `super(...)` as a statement of its own. *)
let constructor_checked ~(definition : Ast.function_definition) ~(made : Parser_basics.class_code) ~refused_at : (unit, Lexer.fault) result =
  if returns_a_value definition.function_statements then class_refused refused_at Returns_value
  else
    match made.parent with
    | Base -> Ok ()
    | Extends _ ->
      if made.super_calls = 0 then class_refused refused_at No_super
      else if not (List.exists is_super_statement definition.function_statements) then class_refused refused_at Nested_super
      else Ok ()

(* The key a parent's method is copied under in the child's methods table,
   for `super.method`. It starts with `þ` (U+00FE), which no JavaScript name
   the parser reads can start with, so no own method meets it. *)
let super_key parent method_name = "\195\190super " ^ parent ^ " " ^ method_name

(* `super.method` in a method: `this` read at the method's super key. *)
let super_method (parser : Parser_basics.state) ~(code : Parser_basics.class_code) ~(parent : Parser_basics.parsed_class) :
    (Ast.expression * Parser_basics.state, Lexer.fault) result =
  let site = Parser_basics.current_position parser in
  Result.bind (Parser_basics.name_after_dot (Parser_basics.next_state (Parser_basics.next_state parser))) (fun (method_name, after) ->
      if List.mem method_name parent.methods then
        let named = { code with supers = code.supers @ [ method_name ] } in
        let receiver = Ast.Name ("this", Unresolved, site) in
        Ok (Ast.Member (receiver, super_key parent.name method_name, site), { after with Parser_basics.receiver = In_method named })
      else class_refused parser (No_such_super method_name))

(* `this`: counted in a constructor, read in a method, refused elsewhere. *)
let this_expression (parser : Parser_basics.state) : (Ast.expression * Parser_basics.state, Lexer.fault) result =
  let this = Ast.Name ("this", Unresolved, Parser_basics.current_position parser) in
  let after = Parser_basics.next_state parser in
  match parser.receiver with
  | Constructing code -> Ok (this, { after with receiver = Constructing { code with this_uses = code.this_uses + 1 } })
  | In_method _ -> Ok (this, after)
  | In_static -> class_refused parser This_in_static
  | No_receiver -> class_refused parser This_outside

(* The items of [items], in order, each once. *)
let distinct items =
  let kept, _ = List.fold_left (fun (kept, seen) each -> if String_set.mem each seen then (kept, seen) else (each :: kept, String_set.add each seen)) ([], String_set.empty) items in
  List.rev kept

(* A class declaration as plain functions (the module's header says which). *)
let class_desugared ~name ~(parent : Parser_basics.parent) ~(body : class_body) ~position : class_desugared =
  let named text = Ast.Name (text, Unresolved, position) in
  let bound text = Ast.Leaf (To_name (text, Unresolved, position)) in
  let declared text init : Ast.declarator = { declarator_pattern = bound text; declarator_init = Initialized init; declarator_position = position } in
  let this = named "this" in
  let inherited : Parser_basics.parsed_class =
    match parent with Extends parent_class -> parent_class | Base -> { name = ""; class_names = []; methods = []; statics = [] }
  in
  let supers = distinct body.supers in
  let passed_on = Ast.Patterned { items = []; rest = Rest_of (bound "#arguments") } in
  let constructor : Ast.function_definition =
    match body.constructor with
    | Written written -> written
    | Default -> (
      let plain : Ast.function_definition =
        { function_name = ""; function_parameters = { names = []; binding = Plain }; function_names = []; function_statements = [];
          function_capture = Captures_nothing; function_form = Ordinary; function_position = position }
      in
      match parent with
      | Base -> plain
      | Extends parent_class ->
        let forwarded = Ast.Call (named ("#construct " ^ parent_class.name), [ Ast.Single this; Spread (named "#arguments", position) ], position) in
        { plain with function_parameters = { names = [ "#arguments" ]; binding = passed_on }; function_names = [ "#arguments" ];
          function_statements = [ Ast.Expression forwarded ] })
  in
  (* A function taking `this` first: its parameters, its pattern's items and its names. *)
  let with_this (definition : Ast.function_definition) : Ast.function_definition =
    let instance_parameter : Ast.defaulted_pattern = { pattern = bound "this"; default = No_default } in
    let binding : Ast.parameter_binding =
      match definition.function_parameters.binding with
      | Plain -> Plain
      | Patterned { items; rest } -> Patterned { items = instance_parameter :: items; rest }
    in
    { definition with
      function_parameters = { names = "this" :: definition.function_parameters.names; binding };
      function_names = "this" :: definition.function_names }
  in
  let inherited_parts, super_parts =
    match parent with
    | Extends parent_class ->
      let parents = named ("#methods " ^ parent_class.name) in
      ( [ Ast.Object_spread (parents, position) ],
        List.map (fun method_name -> Ast.Field { property_key = super_key parent_class.name method_name; property_value = Member (parents, method_name, position) }) supers )
    | Base -> ([], [])
  in
  let own_parts =
    List.rev
      (List.fold_left
         (fun parts (method_definition : Ast.function_definition) ->
           Ast.Field { property_key = method_definition.function_name; property_value = Function { (with_this method_definition) with function_form = Method } } :: parts)
         [] body.methods)
  in
  let methods_table = Ast.Object_lit ((inherited_parts @ own_parts @ super_parts)) in
  let construct = { (with_this constructor) with function_name = "" } in
  let parameters, binding, forwarded =
    match constructor.function_parameters.binding with
    | Plain ->
      ( constructor.function_parameters.names,
        Ast.Plain,
        List.rev (List.fold_left (fun forwarded parameter -> Ast.Single (named parameter) :: forwarded) [] constructor.function_parameters.names) )
    | Patterned _ -> ([ "#arguments" ], passed_on, [ Ast.Spread (named "#arguments", position) ])
  in
  let class_names = name :: inherited.class_names in
  let constructs = Ast.Call (named ("#construct " ^ name), (Ast.Single this :: forwarded), position) in
  let own_table = named ("#methods " ^ name) in
  let maker : Ast.function_definition =
    { function_name = name;
      function_parameters = { names = parameters; binding };
      function_names = parameters @ [ "this" ];
      function_statements =
        [ Ast.Declare (Const, [ declared "this" (Instance (class_names, own_table)) ]); Expression constructs; Return this ];
      function_capture = Captures_nothing;
      function_form = Makes_instances;
      function_position = position }
  in
  let static_names = body.statics |> List.map (fun (method_definition : Ast.function_definition) -> method_definition.function_name) in
  let statics = body.statics |> List.map (fun (method_definition : Ast.function_definition) -> declared (name ^ "." ^ method_definition.function_name) (Function method_definition)) in
  let kept_statics = List.filter (fun each -> not (List.mem each static_names)) inherited.statics in
  let inherited_statics = kept_statics |> List.map (fun each -> declared (name ^ "." ^ each) (named (inherited.name ^ "." ^ each))) in
  let extends = match parent with Extends parent_class -> [ declared ("#extends " ^ name) (named parent_class.name) ] | Base -> [] in
  (* The methods an instance has: the parent's, then each new own one. *)
  let methods =
    List.fold_left
      (fun methods each -> if List.mem each methods then methods else methods @ [ each ])
      inherited.methods
      (body.methods |> List.map (fun (method_definition : Ast.function_definition) -> method_definition.function_name))
  in
  let functions = [ declared ("#methods " ^ name) methods_table; declared ("#construct " ^ name) (Function construct); declared name (Function maker) ] in
  { parsed_class = { name; class_names; methods; statics = static_names @ kept_statics };
    declarators = extends @ functions @ statics @ inherited_statics }

(* A member read: a class's static method by its declared name, any other
   as a member. *)
let member_of (parser : Parser_basics.state) ~receiver ~key ~position : Ast.expression =
  let static_name =
    match receiver with
    | Ast.Name (class_name, _, _) when List.mem class_name parser.class_names -> (
      match List.find_opt (fun (parsed : Parser_basics.parsed_class) -> parsed.name = class_name) parser.classes with
      | Some parsed when List.mem key parsed.statics -> Some (class_name ^ "." ^ key)
      | _ -> None)
    | _ -> None
  in
  match static_name with Some name -> Ast.Name (name, Unresolved, position) | None -> Ast.Member (receiver, key, position)
