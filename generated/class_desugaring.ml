(* Generated from js/roc/ClassDesugaring.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc
open Try_syntax

type class_body_constructor = 
(* port-suspect 2 anonymous-union-type: named for the union in ClassBody's field constructor (Roc line 64) *)
Default | Written of Ast.function_definition

type class_body = { constructor : class_body_constructor; methods : Ast.function_definition Rlist.t; statics : Ast.function_definition Rlist.t; supers : Rstr.t Rlist.t }

type class_refusal = Two_classes_named of Rstr.t | Extends_other | Never_ends | Two_constructors | Two_statics of Rstr.t | Accessors | Fields | Private | Computed_names | Generators | Static_blocks | Named_by_literal | Returns_value | No_super | Nested_super | Super_method_in_constructor | Super_twice | This_before_super | No_such_super of Rstr.t | Super_in_static | Super_unexpected | This_in_static | This_outside | Assigns_class of Rstr.t | Assigns_static | Instanceof_other

type constructor_check = { definition : Ast.function_definition; made : Parser_basics.class_code; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 212) *)
at : Parser_basics.state }

type super_method = { code : Parser_basics.class_code; parent : Parser_basics.parsed_class }

type class_declaration = { name : Rstr.t; parent : Parser_basics.parent; body : class_body; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 328) *)
at : Ast.source_position }

type class_desugared = { parsed_class : Parser_basics.parsed_class; declarators : Ast.declarator Rlist.t }

type member_read = { object_ : Ast.expression; key : Rstr.t; 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 521) *)
at : Ast.source_position }

type class_desugared_inherited_parts_super_parts = 
(* port-suspect 2 anonymous-record-type: named for the record class_desugared builds (Roc line 414) *)
{ inherited_parts : Ast.object_part Rlist.t; super_parts : Ast.object_part Rlist.t }

type class_desugared_binding_forwarded_parameters = 
(* port-suspect 2 anonymous-record-type: named for the record class_desugared builds (Roc line 445) *)
{ binding : Ast.parameter_binding; forwarded : Ast.element Rlist.t; parameters : Rstr.t Rlist.t }

type member_of_not_static = 
(* port-suspect 2 anonymous-union-type: named for the union member_of builds (Roc line 533) *)
Not_static

let class_refusal (refusal : class_refusal) : Rstr.t =
(match refusal with
| Two_classes_named (name) -> (("unsupported: two classes named `" ^ (name) ^ "`"))
| Extends_other -> ("unsupported: `extends` of anything but a class declared above")
| Never_ends -> ("a class that never ends (expected `}`)")
| Two_constructors -> ("SyntaxError: A class may only have one constructor")
| Two_statics (name) -> (("unsupported: two static methods named `" ^ (name) ^ "`"))
| Accessors -> ((Parser_basics.refusal_text (Parser_basics.Accessors)))
| Fields -> ("unsupported: class fields (set them on `this` in the constructor)")
| Private -> ("unsupported: private fields and methods (`#`)")
| Computed_names -> ("unsupported: computed method names")
| Generators -> ((Parser_basics.refusal_text (Parser_basics.Generators)))
| Static_blocks -> ("unsupported: static blocks")
| Named_by_literal -> ("unsupported: a method named by anything but a name")
| Returns_value -> ("unsupported: a constructor that returns a value")
| No_super -> ("unsupported: a derived class's constructor without `super(...)`")
| Nested_super -> ("unsupported: `super(...)` inside a block or an expression")
| Super_method_in_constructor -> ("unsupported: `super.method` in a constructor")
| Super_twice -> ("unsupported: `super(...)` called twice")
| This_before_super -> ("unsupported: `this` before `super(...)`")
| No_such_super (
(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 120) *)
method_) -> (("unsupported: `super." ^ (method_) ^ "`, which no parent class has"))
| Super_in_static -> ("unsupported: `super` in a static method")
| Super_unexpected -> ("SyntaxError: 'super' keyword unexpected here")
| This_in_static -> ("unsupported: `this` in a static method")
| This_outside -> ("unsupported: `this` outside a class's constructor and methods")
| Assigns_class (name) -> (("unsupported: assigning to `" ^ (name) ^ "`, a class's name"))
| Assigns_static -> ("unsupported: assigning to a class's static method or to `super`'s")
| Instanceof_other -> ("unsupported: `instanceof` of anything but a class's name"))

let class_refused (parser : Parser_basics.state) (refusal : class_refusal) : ('a, Lexer.fault) result =
Error ((Parser_basics.fault_here (parser) ((class_refusal (refusal)))))

let class_names_in (tokens : Lexer.token Rlist.t) : (Rstr.t Rlist.t, Lexer.fault) result =

(* port-suspect 1 return-exception: early returns raise the function's Early_return (Roc line 137) *)
let exception Early_return of (Rstr.t Rlist.t, Lexer.fault) result in
try
begin
let names = ref (Rlist.empty) in
let after_class = ref (false) in
Rlist.iter (tokens) (fun current ->
begin
(match (current : Lexer.token).kind with
| Lexer.Name (text) when !after_class -> (begin
(if (Rlist.contains ~eq:Rstr.is_eq (!names) (text)) then (begin
raise (Early_return (Error (({ why = (class_refusal (Two_classes_named (text))); line = (current : Lexer.token).line; column = (current : Lexer.token).column } : Lexer.fault))))
end));
names := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 150) *)
(Rlist.append (!names) (text));
()
end)
| _ -> (()));
after_class := (Equality.token_kind_is_eq ((current : Lexer.token).kind) (Lexer.Name ("class")));
()
end);
Ok (!names)
end
with Early_return value -> value

let class_parent (parser : Parser_basics.state) : (Parser_basics.parent Parser_basics.parsed, Lexer.fault) result =
(if (Parser_basics.is_word (parser) ("extends")) then (begin
let onward = (Parser_basics.next_state (parser)) in
(match ((Parser_basics.current_token (onward)) : Lexer.token).kind with
| Lexer.Name (text) -> ((match (Rlist.find_first ((parser : Parser_basics.state).classes) ((fun parsed ->
(Rstr.is_eq ((parsed : Parser_basics.parsed_class).name) (text))))) with
| Ok (parent) -> (Ok ((let evaluated_1 = (Parser_basics.next_state (onward)) in
let evaluated_2 = Parser_basics.Extends (parent) in
({ parser = evaluated_1; value = evaluated_2 } : _ Parser_basics.parsed))))
| Error (No_match) -> ((class_refused (onward) (Extends_other)))))
| _ -> ((class_refused (onward) (Extends_other))))
end)
else (begin
Ok (({ parser = parser; value = Parser_basics.Base } : _ Parser_basics.parsed))
end))

let method_key (parser : Parser_basics.state) : (Rstr.t, Lexer.fault) result =
begin

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 180) *)
let after = (Parser_basics.next_token (parser)) in
let refuse = (fun refusal ->
(class_refused (parser) (refusal))) in
let ends_a_field = (((Equality.token_kind_is_eq ((after : Lexer.token).kind) (Lexer.Punct ("=")))) || ((((Equality.token_kind_is_eq ((after : Lexer.token).kind) (Lexer.Punct (";")))) || ((Equality.token_kind_is_eq ((after : Lexer.token).kind) (Lexer.Punct ("}"))))))) in
(match ((Parser_basics.current_token (parser)) : Lexer.token).kind with
| Lexer.Name (text) when (Equality.token_kind_is_eq ((after : Lexer.token).kind) (Lexer.Punct ("("))) -> (Ok (text))
| Lexer.Name (text) when (((Rstr.is_eq (text) ("get"))) || ((((Rstr.is_eq (text) ("set"))) || ((Rstr.is_eq (text) ("async")))))) -> ((refuse (Accessors)))
| Lexer.Name (_) -> (begin
(if ((ends_a_field) || ((Equality.break_is_eq ((after : Lexer.token).before) (Lexer.New_line)))) then (begin
(refuse (Fields))
end)
else (begin
let name_end = (Parser_basics.next_state (parser)) in
Error ((Parser_basics.fault_here (name_end) ("expected `(` after a method's name")))
end))
end)
| Lexer.Punct ("#") -> ((refuse (Private)))
| Lexer.Punct ("[") -> ((refuse (Computed_names)))
| Lexer.Punct ("*") -> ((refuse (Generators)))
| Lexer.Punct ("{") -> ((refuse (Static_blocks)))
| (Lexer.Text (_) | Lexer.Number (_, _)) -> ((refuse (Named_by_literal)))
| other -> (begin
let found = (Parser_basics.token_text (other)) in
Error ((Parser_basics.fault_here (parser) (("expected a method's name, found " ^ (found)))))
end))
end

let is_super_statement (listed : Ast.statement) : bool =
(match listed with
| Ast.Expression (Ast.Call (callee, _, _)) -> ((match callee with
| Ast.Name (called, _, _) -> ((Rstr.starts_with (called) ("#construct ")))
| _ -> (false)))
| _ -> (false))

let rec returns_a_value (statements : Ast.statement Rlist.t) : bool =
(Rlist.any (statements) (statement_returns_a_value))

and statement_returns_a_value (listed : Ast.statement) : bool =
(match listed with
| Ast.Return (Ast.Undefined) -> (false)
| Ast.Return (_) -> (true)
| Ast.If (_, yes, no) -> ((returns_a_value ((Rlist.of_list [ yes; no ]))))
| Ast.While (loop) -> ((statement_returns_a_value ((loop : Ast.while_loop).while_body)))
| Ast.For (loop) -> ((statement_returns_a_value ((loop : Ast.for_loop).for_body)))
| Ast.For_of (loop) -> ((statement_returns_a_value ((loop : Ast.for_of_loop).for_of_body)))
| Ast.Block_statement (inner) -> ((returns_a_value ((inner : Ast.block).block_statements)))
| Ast.Try (tried) -> (begin
let caught = (match (tried : Ast.try_statement).handler with
| Caught (clause) -> ((returns_a_value (((clause : Ast.catch_clause).catch_body : Ast.block).block_statements)))
| Uncaught -> (false)) in
let finally = (match (tried : Ast.try_statement).finalizer with
| Ast.Finally (final_block) -> ((returns_a_value ((final_block : Ast.block).block_statements)))
| Ast.No_finally -> (false)) in
(((returns_a_value (((tried : Ast.try_statement).block : Ast.block).block_statements))) || (((caught) || (finally))))
end)
| Ast.Switch (switched) -> (begin
let returns = (fun case ->
(returns_a_value ((case : Ast.case).case_statements))) in
(Rlist.any ((switched : Ast.switch_statement).switch_cases) (returns))
end)
| Ast.Labelled (_, inner) -> ((statement_returns_a_value (inner)))
| _ -> (false))

(* port-suspect 2 record-as-named-arguments: 1 callers, every one a literal; reads every field; suggested: constructor_checked ~definition ~made ~at (Roc line 216) *)
let constructor_checked (({ definition = definition; made = made; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 216) *)
at; _ } : constructor_check) : constructor_check) : (unit, Lexer.fault) result =
(if (returns_a_value ((definition : Ast.function_definition).function_statements)) then (begin
(class_refused (at) (Returns_value))
end)
else (begin
(match (made : Parser_basics.class_code).parent with
| Parser_basics.Base -> (Ok (()))
| Parser_basics.Extends (_) -> (begin
(if (U64.is_eq ((made : Parser_basics.class_code).super_calls) (0)) then (begin
(class_refused (at) (No_super))
end)
else ((if (not ((Rlist.any ((definition : Ast.function_definition).function_statements) (is_super_statement)))) then (begin
(class_refused (at) (Nested_super))
end)
else (begin
Ok (())
end))))
end))
end))

let super_key (parent : Rstr.t) (
(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 286) *)
method_ : Rstr.t) : Rstr.t =
("\195\190super " ^ (parent) ^ " " ^ (method_))

(* port-suspect 2 record-as-named-arguments: 1 callers, every one a literal; reads every field; suggested: super_method parser ~code ~parent (Roc line 291) *)
let super_method (parser : Parser_basics.state) (({ code = code; parent = parent; _ } : super_method) : super_method) : Parser_basics.parsed_expression =
begin
let site = (Parser_basics.current_position (parser)) in
let* tried_1 = (Parser_basics.name_after_dot ((Parser_basics.next_state ((Parser_basics.next_state (parser)))))) in

(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 293) *)
let method_ = tried_1 in
(if (Rlist.contains ~eq:Rstr.is_eq ((parent : Parser_basics.parsed_class).methods) ((method_ : _ Parser_basics.parsed).value)) then (begin
let named = ({ (code) with supers = (Rlist.append ((code : Parser_basics.class_code).supers) ((method_ : _ Parser_basics.parsed).value)) } : Parser_basics.class_code) in
let key = (super_key ((parent : Parser_basics.parsed_class).name) ((method_ : _ Parser_basics.parsed).value)) in
let receiver = Ast.Name ("this", Ast.Unresolved, site) in
Ok ((let evaluated_1 = ({ ((method_ : _ Parser_basics.parsed).parser) with receiver = Parser_basics.In_method (named) } : Parser_basics.state) in
let evaluated_2 = Ast.Member (receiver, key, site) in
({ parser = evaluated_1; value = evaluated_2 } : _ Parser_basics.parsed)))
end)
else (begin
(class_refused (parser) (No_such_super ((method_ : _ Parser_basics.parsed).value)))
end))
end

let this_expression (parser : Parser_basics.state) : Parser_basics.parsed_expression =
begin
let this = Ast.Name ("this", Ast.Unresolved, (Parser_basics.current_position (parser))) in

(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 311) *)
let after = (Parser_basics.next_state (parser)) in
(match (parser : Parser_basics.state).receiver with
| Parser_basics.Constructing (code) -> (begin
let counted = ({ (code) with this_uses = (U64.plus ((code : Parser_basics.class_code).this_uses) (1)) } : Parser_basics.class_code) in
Ok (({ parser = ({ (after) with receiver = Parser_basics.Constructing (counted) } : Parser_basics.state); value = this } : _ Parser_basics.parsed))
end)
| Parser_basics.In_method (_) -> (Ok (({ parser = after; value = this } : _ Parser_basics.parsed)))
| Parser_basics.In_static -> ((class_refused (parser) (This_in_static)))
| Parser_basics.No_receiver -> ((class_refused (parser) (This_outside))))
end

(* port-suspect 4 long-function: 174 lines (Roc line 341) *)

(* port-suspect 2 record-as-named-arguments: 1 callers, every one a literal; reads every field; suggested: class_desugared ~name ~parent ~body ~at (Roc line 341) *)
let class_desugared (({ name = name; parent = parent; body = body; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 341) *)
at; _ } : class_declaration) : class_declaration) : (class_desugared, Lexer.fault) result =
begin
let named = (fun text ->
Ast.Name (text, Ast.Unresolved, at)) in
let bound = (fun text ->
Ast.Leaf (Ast.To_name (text, Ast.Unresolved, at))) in
let declared = (fun text init ->
(let evaluated_1 = (bound (text)) in
let evaluated_2 = Ast.Initialized (init) in
({ declarator_pattern = evaluated_1; declarator_init = evaluated_2; declarator_position = at } : Ast.declarator))) in
let this = (named ("this")) in
let inherited = (match parent with
| Parser_basics.Extends (parent_class) -> (parent_class)
| Parser_basics.Base -> (({ name = ""; class_names = Rlist.empty; methods = Rlist.empty; statics = Rlist.empty } : Parser_basics.parsed_class))) in
let supers = ref (Rlist.empty) in
Rlist.iter ((body).supers) (fun each ->
begin
(if (not ((Rlist.contains ~eq:Rstr.is_eq (!supers) (each)))) then (begin
supers := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 357) *)
(Rlist.append (!supers) (each));
()
end))
end);
let passed_on = (Ast.Patterned { items = Rlist.empty; rest = Ast.Rest_of ((bound ("#arguments"))) }) in
let constructor = (match (body).constructor with
| Written (written) -> (written)
| Default -> ((match parent with
| Parser_basics.Base -> (({ function_name = ""; function_parameters = Rlist.empty; function_binding = Ast.Plain; function_names = Rlist.empty; function_statements = Rlist.empty; function_capture = Ast.Captures_nothing; function_form = Ast.Ordinary; function_position = at } : Ast.function_definition))
| Parser_basics.Extends (parent_class) -> (({ function_name = ""; function_parameters = (Rlist.of_list [ "#arguments" ]); function_binding = passed_on; function_names = (Rlist.of_list [ "#arguments" ]); function_statements = (Rlist.of_list [ Ast.Expression ((let evaluated_1 = (named (("#construct " ^ ((parent_class : Parser_basics.parsed_class).name)))) in
let evaluated_2 = (let evaluated_1 = Ast.Single (this) in
let evaluated_2 = Ast.Spread ((named ("#arguments")), at) in
(Rlist.of_list [ evaluated_1; evaluated_2 ])) in
Ast.Call (evaluated_1, evaluated_2, at))) ]); function_capture = Ast.Captures_nothing; function_form = Ast.Ordinary; function_position = at } : Ast.function_definition))))) in
let instance_parameter = ({ parameter_pattern = (bound ("this")); parameter_default = Ast.No_default } : Ast.parameter) in
let as_method = (fun 
(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 396) *)
method_ ->
(let evaluated_2 = (Rlist.concat ((Rlist.of_list [ "this" ])) ((method_ : Ast.function_definition).function_parameters)) in
let evaluated_3 = (match (method_ : Ast.function_definition).function_binding with
| Ast.Plain -> (Ast.Plain)
| Ast.Patterned { items = items; rest = rest; _ } -> (begin
let with_instance = (Rlist.concat ((Rlist.of_list [ instance_parameter ])) (items)) in
(Ast.Patterned { items = with_instance; rest = rest })
end)) in
let evaluated_4 = (Rlist.concat ((Rlist.of_list [ "this" ])) ((method_ : Ast.function_definition).function_names)) in
({ (method_) with function_parameters = evaluated_2; function_binding = evaluated_3; function_names = evaluated_4; function_form = Ast.Method } : Ast.function_definition))) in
let ({ inherited_parts = inherited_parts; super_parts = super_parts; _ } : class_desugared_inherited_parts_super_parts) = (match parent with
| Parser_basics.Extends (parent_class) -> (begin
let parents = (named (("#methods " ^ ((parent_class : Parser_basics.parsed_class).name)))) in
(let evaluated_1 = (Rlist.of_list [ Ast.Object_spread (parents, at) ]) in
let evaluated_2 = (Rlist.map (!supers) ((fun 
(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 417) *)
method_ ->
begin
let parent_method = Ast.Member (parents, method_, at) in
let key = (super_key ((parent_class : Parser_basics.parsed_class).name) (method_)) in
(Ast.Field { property_key = key; property_value = parent_method })
end))) in
({ inherited_parts = evaluated_1; super_parts = evaluated_2 } : class_desugared_inherited_parts_super_parts))
end)
| Parser_basics.Base -> (({ inherited_parts = Rlist.empty; super_parts = Rlist.empty } : class_desugared_inherited_parts_super_parts))) in
let own_parts = (Rlist.map ((body).methods) ((fun 
(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 428) *)
method_ ->
(Ast.Field { property_key = (method_ : Ast.function_definition).function_name; property_value = Ast.Function ((as_method (method_))) })))) in
let methods_table = Ast.Object_lit ((Rlist.concat ((Rlist.concat (inherited_parts) (own_parts))) (super_parts))) in
let construct = (let evaluated_3 = (Rlist.concat ((Rlist.of_list [ "this" ])) ((constructor : Ast.function_definition).function_parameters)) in
let evaluated_4 = (match (constructor : Ast.function_definition).function_binding with
| Ast.Plain -> (Ast.Plain)
| Ast.Patterned { items = items; rest = rest; _ } -> (begin
let with_instance = (Rlist.concat ((Rlist.of_list [ instance_parameter ])) (items)) in
(Ast.Patterned { items = with_instance; rest = rest })
end)) in
let evaluated_5 = (Rlist.concat ((Rlist.of_list [ "this" ])) ((constructor : Ast.function_definition).function_names)) in
({ (constructor) with function_name = ""; function_parameters = evaluated_3; function_binding = evaluated_4; function_names = evaluated_5 } : Ast.function_definition)) in
let ({ parameters = parameters; binding = binding; forwarded = forwarded; _ } : class_desugared_binding_forwarded_parameters) = (match (constructor : Ast.function_definition).function_binding with
| Ast.Plain -> (({ parameters = (constructor : Ast.function_definition).function_parameters; binding = Ast.Plain; forwarded = (Rlist.map ((constructor : Ast.function_definition).function_parameters) ((fun parameter ->
Ast.Single ((named (parameter)))))) } : class_desugared_binding_forwarded_parameters))
| Ast.Patterned (_) -> (({ parameters = (Rlist.of_list [ "#arguments" ]); binding = passed_on; forwarded = (Rlist.of_list [ Ast.Spread ((named ("#arguments")), at) ]) } : class_desugared_binding_forwarded_parameters))) in
let class_names = (Rlist.concat ((Rlist.of_list [ name ])) ((inherited : Parser_basics.parsed_class).class_names)) in
let constructs = (let evaluated_1 = (named (("#construct " ^ (name)))) in
let evaluated_2 = (Rlist.concat ((Rlist.of_list [ Ast.Single (this) ])) (forwarded)) in
Ast.Call (evaluated_1, evaluated_2, at)) in
let own_table = (named (("#methods " ^ (name)))) in
let maker = (let evaluated_4 = (Rlist.append (parameters) ("this")) in
let evaluated_5 = (let evaluated_1 = Ast.Declare (Ast.Const, (Rlist.of_list [ (declared ("this") (Ast.Instance (class_names, own_table))) ])) in
let evaluated_2 = Ast.Expression (constructs) in
let evaluated_3 = Ast.Return (this) in
(Rlist.of_list [ evaluated_1; evaluated_2; evaluated_3 ])) in
({ function_name = name; function_parameters = parameters; function_binding = binding; function_names = evaluated_4; function_statements = evaluated_5; function_capture = Ast.Captures_nothing; function_form = Ast.Makes_instances; function_position = at } : Ast.function_definition)) in
let own_statics = (Rlist.map ((body).statics) ((fun 
(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 477) *)
method_ ->
(method_ : Ast.function_definition).function_name))) in
let statics = (Rlist.map ((body).statics) ((fun 
(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 479) *)
method_ ->
(declared (((name) ^ "." ^ ((method_ : Ast.function_definition).function_name))) (Ast.Function (method_)))))) in
let kept_statics = (Rlist.drop_if ((inherited : Parser_basics.parsed_class).statics) ((fun each ->
(Rlist.contains ~eq:Rstr.is_eq (own_statics) (each))))) in
let inherited_statics = (Rlist.map (kept_statics) ((fun each ->
(declared (((name) ^ "." ^ (each))) ((named ((((inherited : Parser_basics.parsed_class).name) ^ "." ^ (each))))))))) in
let extends = (match parent with
| Parser_basics.Extends (parent_class) -> ((Rlist.of_list [ (declared (("#extends " ^ (name))) ((named ((parent_class : Parser_basics.parsed_class).name)))) ]))
| Parser_basics.Base -> (Rlist.empty)) in
let methods = ref ((inherited : Parser_basics.parsed_class).methods) in
let method_names_so_far = ref ((Rset.from_list ((inherited : Parser_basics.parsed_class).methods))) in
Rlist.iter ((body).methods) (fun 
(* port-suspect 1 keyword-rename: method is an OCaml keyword (Roc line 491) *)
method_ ->
begin
(if (not ((Rset.contains (!method_names_so_far) ((method_ : Ast.function_definition).function_name)))) then (begin
methods := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 493) *)
(Rlist.append (!methods) ((method_ : Ast.function_definition).function_name));
method_names_so_far := (Rset.insert (!method_names_so_far) ((method_ : Ast.function_definition).function_name));
()
end))
end);
let functions = (let evaluated_1 = (declared (("#methods " ^ (name))) (methods_table)) in
let evaluated_2 = (declared (("#construct " ^ (name))) (Ast.Function (construct))) in
let evaluated_3 = (declared (name) (Ast.Function (maker))) in
(Rlist.of_list [ evaluated_1; evaluated_2; evaluated_3 ])) in
Ok ((let evaluated_1 = ({ name = name; class_names = class_names; methods = !methods; statics = (Rlist.concat (own_statics) (kept_statics)) } : Parser_basics.parsed_class) in
let evaluated_2 = (let evaluated_1 = (Rlist.concat (extends) (functions)) in
let evaluated_2 = (Rlist.concat (statics) (inherited_statics)) in
(Rlist.concat (evaluated_1) (evaluated_2))) in
({ parsed_class = evaluated_1; declarators = evaluated_2 } : class_desugared)))
end

(* port-suspect 2 record-as-named-arguments: 1 callers, every one a literal; reads every field; suggested: member_of parser ~object ~key ~at (Roc line 525) *)
let member_of (parser : Parser_basics.state) (({ object_ = 
(* port-suspect 1 keyword-rename: object is an OCaml keyword (Roc line 525) *)
object_; key = key; at = 
(* port-suspect 1 bare-preposition-name: at is a preposition alone (Roc line 525) *)
at; _ } : member_read) : member_read) : Ast.expression =
begin
let static_name = (match object_ with
| Ast.Name (class_name, _, _) when (Rlist.contains ~eq:Rstr.is_eq ((parser : Parser_basics.state).class_names) (class_name)) -> (begin
let declared = (Rlist.find_first ((parser : Parser_basics.state).classes) ((fun parsed ->
(Rstr.is_eq ((parsed : Parser_basics.parsed_class).name) (class_name))))) in
(match declared with
| Ok (parsed) when (Rlist.contains ~eq:Rstr.is_eq ((parsed : Parser_basics.parsed_class).statics) (key)) -> (Ok (((class_name) ^ "." ^ (key))))
| _ -> (Error (Not_static)))
end)
| _ -> (Error (Not_static))) in
(match static_name with
| Ok (name) -> (Ast.Name (name, Ast.Unresolved, at))
| Error (Not_static) -> (Ast.Member (object_, key, at)))
end
