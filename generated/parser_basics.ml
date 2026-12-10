(* Generated from js/roc/ParserBasics.roc by the transpiler (transpiler/, scripts/transpile.shale). Never edited by hand: fix the
   transpiler, the support library or the Roc. *)

open Roc

type enclosure = Looping | Switching | Loop_label of Rstr.t | Block_label of Rstr.t

type parsed_class = { name : Rstr.t; class_names : Rstr.t Rlist.t; methods : Rstr.t Rlist.t; statics : Rstr.t Rlist.t }

type parent = Base | Extends of parsed_class

type class_code = { parent : parent; this_uses : int; super_calls : int; supers : Rstr.t Rlist.t }

type receiver = No_receiver | Constructing of class_code | In_method of class_code | In_static

type state = { tokens : Lexer.token Rlist.t; token_index : int; functions : int; enclosing : enclosure Rlist.t; class_names : Rstr.t Rlist.t; classes : parsed_class Rlist.t; receiver : receiver }

type 'a parsed = { parser : state; value : 'a }

type parsed_expression = (Ast.expression parsed, Lexer.fault) result

type refusal = Accessors | Generators | Computed_names | Private_names | Colon_expected

type unsupported_word_error = 
(* port-suspect 2 anonymous-union-type: named for the union unsupported_word takes as error (Roc line 258) *)
Supported

let enclosure_is_eq (a : enclosure) (b : enclosure) =
match (a, b) with
| Looping, Looping -> true
| Switching, Switching -> true
| Loop_label (x1), Loop_label (y1) -> Rstr.is_eq x1 y1
| Block_label (x1), Block_label (y1) -> Rstr.is_eq x1 y1
| _ -> false

let state_inside (parser : state) (enclosure : enclosure) : state =
({ (parser) with enclosing = (Rlist.append ((parser).enclosing) (enclosure)) } : state)

let state_outside (
(* port-suspect 1 bare-preposition-name: after is a preposition alone (Roc line 52) *)
after : state) (
(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 52) *)
before : state) : state =
({ (after) with enclosing = (before).enclosing } : state)

let label_names (enclosing : enclosure Rlist.t) : Rstr.t Rlist.t =
begin
let names = ref (Rlist.empty) in
Rlist.iter (enclosing) (fun each ->
begin
(match each with
| Loop_label (name) -> (begin
names := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 61) *)
(Rlist.append (!names) (name));
()
end)
| Block_label (name) -> (begin
names := 
(* port-suspect 2 append-in-loop: a list grown inside a loop (Roc line 64) *)
(Rlist.append (!names) (name));
()
end)
| _ -> (()))
end);
!names
end

let label_number (enclosing : enclosure Rlist.t) (name : Rstr.t) : int =
begin
let at = ref (0) in
let found = ref (0) in
Rlist.iter ((label_names (enclosing))) (fun each ->
begin
(if (Rstr.is_eq (each) (name)) then (begin
found := !at;
()
end));
at := (U64.plus (!at) (1));
()
end);
!found
end

let current_token (parser : state) : Lexer.token =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 92) *)
(match (Rlist.get ((parser).tokens) ((parser).token_index)) with Ok value -> value | Error _ -> (Crash.crash "ParserBasics.token: the parser never passes the end token"))

let next_token (parser : state) : Lexer.token =

(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 95) *)
(match (Rlist.get ((parser).tokens) ((U64.plus ((parser).token_index) (1)))) with Ok value -> value | Error _ -> (current_token (parser)))

let is_end (parser : state) : bool =
(Equality.token_kind_is_eq (((current_token (parser)) : Lexer.token).kind) (Lexer.End))

let next_state (parser : state) : state =
(if (is_end (parser)) then (begin
parser
end)
else (begin
({ (parser) with token_index = (U64.plus ((parser).token_index) (1)) } : state)
end))

let is_punct (parser : state) (text : Rstr.t) : bool =
(let evaluated_1 = ((current_token (parser)) : Lexer.token).kind in
let evaluated_2 = Lexer.Punct (text) in
(Equality.token_kind_is_eq (evaluated_1) (evaluated_2)))

let is_word (parser : state) (text : Rstr.t) : bool =
(let evaluated_1 = ((current_token (parser)) : Lexer.token).kind in
let evaluated_2 = Lexer.Name (text) in
(Equality.token_kind_is_eq (evaluated_1) (evaluated_2)))

let position_of_token (current : Lexer.token) : Ast.source_position =
({ line = (current : Lexer.token).line; column = (current : Lexer.token).column } : Ast.source_position)

let current_position (parser : state) : Ast.source_position =
(position_of_token ((current_token (parser))))

let fault_here (parser : state) (why : Rstr.t) : Lexer.fault =
begin
let current = (current_token (parser)) in
({ why = why; line = (current : Lexer.token).line; column = (current : Lexer.token).column } : Lexer.fault)
end

let fault_at (site : Ast.source_position) (why : Rstr.t) : Lexer.fault =
({ why = why; line = (site : Ast.source_position).line; column = (site : Ast.source_position).column } : Lexer.fault)

let token_text (kind : Lexer.token_kind) : Rstr.t =
(match kind with
| Lexer.Number (number, _) -> ((Number_text.text_for (number)))
| Lexer.Text (_) -> ("a string")
| Lexer.Name (text) -> (("`" ^ (text) ^ "`"))
| Lexer.Punct (text) -> (("`" ^ (text) ^ "`"))
| Lexer.Template_whole (_) -> ("a template literal")
| Lexer.Template_head (_) -> ("a template literal")
| Lexer.Template_middle (_) -> ("the middle of a template literal")
| Lexer.Template_tail (_) -> ("the end of a template literal")
| Lexer.End -> ("the end of the program"))

let expect_punct (parser : state) (text : Rstr.t) : (state, Lexer.fault) result =
(if (is_punct (parser) (text)) then (begin
Ok ((next_state (parser)))
end)
else (begin
Error ((fault_here (parser) (("expected `" ^ (text) ^ "`, found " ^ ((token_text (((current_token (parser)) : Lexer.token).kind)))))))
end))

let end_of_statement (parser : state) : (state, Lexer.fault) result =
begin
let current = (current_token (parser)) in
(if (is_punct (parser) (";")) then (begin
Ok ((next_state (parser)))
end)
else ((if (((is_punct (parser) ("}"))) || ((((Equality.token_kind_is_eq ((current : Lexer.token).kind) (Lexer.End))) || ((Equality.break_is_eq ((current : Lexer.token).before) (Lexer.New_line)))))) then (begin
Ok (parser)
end)
else (begin
Error ((fault_here (parser) (("expected `;` or a line break, found " ^ ((token_text ((current : Lexer.token).kind)))))))
end))))
end

let class_redeclared (name : Rstr.t) : Rstr.t =
("unsupported: `" ^ (name) ^ "` declared again, a class's name")

let reserved_words : Rstr.t Rlist.t = (Rlist.of_list [ "break"; "case"; "catch"; "class"; "const"; "continue"; "debugger"; "default"; "delete"; "do"; "else"; "export"; "extends"; "false"; "finally"; "for"; "function"; "if"; "import"; "in"; "instanceof"; "let"; "new"; "null"; "return"; "super"; "switch"; "this"; "throw"; "true"; "try"; "typeof"; "var"; "void"; "while"; "with"; "yield"; "undefined" ])

let is_reserved (text : Rstr.t) : bool =
(Rlist.contains ~eq:Rstr.is_eq (reserved_words) (text))

let name_here (parser : state) (what : Rstr.t) : (Rstr.t parsed, Lexer.fault) result =
(match ((current_token (parser)) : Lexer.token).kind with
| Lexer.Name (text) -> (begin
(if (is_reserved (text)) then (begin
Error ((fault_here (parser) (("`" ^ (text) ^ "` is a reserved word, not " ^ (what)))))
end)
else ((if (Rlist.contains ~eq:Rstr.is_eq ((parser : state).class_names) (text)) then (begin
Error ((fault_here (parser) ((class_redeclared (text)))))
end)
else (begin
Ok (({ parser = (next_state (parser)); value = text } : _ parsed))
end))))
end)
| other -> (Error ((fault_here (parser) (("expected " ^ (what) ^ ", found " ^ ((token_text (other)))))))))

let unsupported_word (text : Rstr.t) : (Rstr.t, unsupported_word_error) result =
(match text with
| "class" -> (Ok ("unsupported: class expressions"))
| "var" -> (Ok ("unsupported: `var` (use `let` or `const`)"))
| "delete" -> (Ok ("unsupported: `delete`"))
| "void" -> (Ok ("unsupported: `void`"))
| "import" -> (Ok ("unsupported: modules (`import`)"))
| "export" -> (Ok ("unsupported: modules (`export`)"))
| "async" -> (Ok ("unsupported: async functions"))
| "await" -> (Ok ("unsupported: `await`"))
| "yield" -> (Ok ("unsupported: generators (`yield`)"))
| "with" -> (Ok ("unsupported: `with`"))
| "eval" -> (Ok ("unsupported: `eval`"))
| "arguments" -> (Ok ("unsupported: `arguments`"))
| "debugger" -> (Ok ("unsupported: `debugger`"))
| _ -> (Error (Supported)))

let refuse_unsupported_word (parser : state) : (unit, Lexer.fault) result =
(match ((current_token (parser)) : Lexer.token).kind with
| Lexer.Name (text) -> ((match (unsupported_word (text)) with
| Ok (why) -> (Error ((fault_here (parser) (why))))
| Error (Supported) -> (Ok (()))))
| _ -> (Ok (())))

let capture_since (parser : state) (
(* port-suspect 1 bare-preposition-name: before is a preposition alone (Roc line 287) *)
before : int) : Ast.capture =
(if (U64.is_gt ((parser).functions) (before)) then (begin
Ast.Captures
end)
else (begin
Ast.Captures_nothing
end))

let rec is_loop_start (parser : state) : bool =
(match ((current_token (parser)) : Lexer.token).kind with
| (Lexer.Name ("for") | Lexer.Name ("while") | Lexer.Name ("do")) -> (true)
| Lexer.Name (text) when (((let evaluated_1 = ((next_token (parser)) : Lexer.token).kind in
let evaluated_2 = Lexer.Punct (":") in
(Equality.token_kind_is_eq (evaluated_1) (evaluated_2)))) && ((not ((is_reserved (text)))))) -> (begin
(is_loop_start ((next_state ((next_state (parser))))))
end)
| _ -> (false))

let after_part (parser : state) (close : Rstr.t) (what : Rstr.t) : (state, Lexer.fault) result =
(if (is_punct (parser) (",")) then (begin
Ok ((next_state (parser)))
end)
else ((if (is_punct (parser) (close)) then (begin
Ok (parser)
end)
else (begin
Error ((fault_here (parser) (("expected `,` or `" ^ (close) ^ "` in " ^ (what) ^ ", found " ^ ((token_text (((current_token (parser)) : Lexer.token).kind)))))))
end))))

let matching_close (parser : state) : int =
begin
let i = ref ((parser).token_index) in
let depth = ref (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 403) *)
0) in
let found = ref (false) in
while (((not (!found))) && ((U64.is_lt (!i) ((Rlist.len ((parser).tokens)))))) do
begin
let current = 
(* port-suspect 3 default-on-missing: an Err replaced by a default (Roc line 406) *)
(match (Rlist.get ((parser).tokens) (!i)) with Ok value -> value | Error _ -> (Crash.crash "ParserBasics.matching_close: inside the tokens")) in
let opens = (let evaluated_1 = Lexer.Punct ("(") in
let evaluated_2 = Lexer.Punct ("[") in
let evaluated_3 = Lexer.Punct ("{") in
(Rlist.of_list [ evaluated_1; evaluated_2; evaluated_3 ])) in
(if (Rlist.contains ~eq:Equality.token_kind_is_eq (opens) ((current : Lexer.token).kind)) then (begin
depth := (I64.plus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 413) *)
1));
i := (U64.plus (!i) (1));
()
end)
else ((if (((Equality.token_kind_is_eq ((current : Lexer.token).kind) (Lexer.Punct (")")))) || ((((Equality.token_kind_is_eq ((current : Lexer.token).kind) (Lexer.Punct ("]")))) || ((Equality.token_kind_is_eq ((current : Lexer.token).kind) (Lexer.Punct ("}"))))))) then (begin
depth := (I64.minus (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 416) *)
1));
(if (I64.is_eq (!depth) (
(* port-suspect 2 dec-as-int: Roc's Dec default, used only as a whole number (Roc line 417) *)
0)) then (begin
found := true;
()
end)
else (begin
i := (U64.plus (!i) (1));
()
end))
end)
else ((if (Equality.token_kind_is_eq ((current : Lexer.token).kind) (Lexer.End)) then (begin
found := true;
()
end)
else (begin
i := (U64.plus (!i) (1));
()
end))))))
end
done;
!i
end

let is_pattern_assignment (parser : state) : bool =
(if (((is_punct (parser) ("["))) || ((is_punct (parser) ("{")))) then (begin
(match (Rlist.get ((parser).tokens) ((U64.plus ((matching_close (parser))) (1)))) with
| Ok (current) -> ((Equality.token_kind_is_eq ((current : Lexer.token).kind) (Lexer.Punct ("="))))
| Error (Out_of_bounds) -> (false))
end)
else (begin
false
end))

let after_binding (parser : state) : state =
(if (((is_punct (parser) ("["))) || ((is_punct (parser) ("{")))) then (begin
({ (parser) with token_index = (let evaluated_1 = (U64.plus ((matching_close (parser))) (1)) in
let evaluated_2 = 
(* port-suspect 2 checked-u64-sub: crashes below 0, as Roc does (Roc line 341) *)
(U64.minus ((Rlist.len ((parser).tokens))) (1)) in
(U64.min (evaluated_1) (evaluated_2))) } : state)
end)
else (begin
(next_state (parser))
end))

let is_arrow_start (parser : state) : bool =
(match ((current_token (parser)) : Lexer.token).kind with
| Lexer.Name (_) -> ((let evaluated_1 = ((next_token (parser)) : Lexer.token).kind in
let evaluated_2 = Lexer.Punct ("=>") in
(Equality.token_kind_is_eq (evaluated_1) (evaluated_2))))
| Lexer.Punct ("(") -> (begin
let close = (matching_close (parser)) in
(match (Rlist.get ((parser).tokens) ((U64.plus (close) (1)))) with
| Ok (current) -> ((Equality.token_kind_is_eq ((current : Lexer.token).kind) (Lexer.Punct ("=>"))))
| Error (Out_of_bounds) -> (false))
end)
| _ -> (false))

let refuse_operator (parser : state) (puncts : Rstr.t Rlist.t) (why : Rstr.t) : (unit, Lexer.fault) result =
(match ((current_token (parser)) : Lexer.token).kind with
| Lexer.Punct (text) when (Rlist.contains ~eq:Rstr.is_eq (puncts) (text)) -> (Error ((fault_here (parser) (((why) ^ " (`" ^ (text) ^ "`)")))))
| _ -> (Ok (())))

let refusal_text (refusal : refusal) : Rstr.t =
(match refusal with
| Accessors -> ("unsupported: getters, setters and async methods")
| Generators -> ("unsupported: generators")
| Computed_names -> ("unsupported: computed property names")
| Private_names -> ("unsupported: private names")
| Colon_expected -> ("expected `:` after a property's name"))

let refusal_here (parser : state) (refusal : refusal) : ('a, Lexer.fault) result =
Error ((fault_here (parser) ((refusal_text (refusal)))))

let name_after_dot (parser : state) : (Rstr.t parsed, Lexer.fault) result =
(match ((current_token (parser)) : Lexer.token).kind with
| Lexer.Name (text) -> (Ok (({ parser = (next_state (parser)); value = text } : _ parsed)))
| Lexer.Punct ("#") -> ((refusal_here (parser) (Private_names)))
| other -> (Error ((fault_here (parser) (("expected a property's name after `.`, found " ^ ((token_text (other)))))))))
