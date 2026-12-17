(* The hand-owned compiler's rules that no oracle can hold: Roc's Str is
   always UTF-8, so the oracles have no source that is not. *)

let failures = ref 0
let checks = ref 0

let check name ok =
  incr checks;
  if not ok then begin
    incr failures;
    Printf.printf "FAIL %s\n" name
  end

let fault_of text = match Lexer.tokens text with Ok _ -> None | Error (fault : Lexer.fault) -> Some fault.why

(* The parser's state at the first token of [text]. *)
let state_of text : Parser_basics.state =
  match Lexer.tokens text with
  | Error _ -> failwith ("the lexer refused " ^ text)
  | Ok tokens -> Parser_basics.start tokens ~class_names:[]

let () =
  check "a Latin-1 byte in a string is a fault" (fault_of "let s = \"caf\xe9\";" = Some "a source that is not UTF-8");
  check "half a character at the end is a fault" (fault_of "x \xc3" = Some "a source that is not UTF-8");
  check "a UTF-8 character in a string is read" (match Lexer.tokens "let s = \"caf\xc3\xa9\";" with Ok _ -> true | Error _ -> false);
  check "a NUL is still its own fault" (fault_of "a\000\xe9" = Some "a NUL byte in the source");
  (* ParserBasics' lookahead over the token array, each beside its near miss. *)
  check "the close of `(a, [b])` is its `)`" (Parser_basics.matching_close (state_of "(a, [b]) => c") = 6);
  check "an arrow function's start" (Parser_basics.is_arrow_start (state_of "(a, [b]) => c"));
  check "a parenthesized operand is no arrow's start" (not (Parser_basics.is_arrow_start (state_of "(a) + b")));
  check "an unclosed bracket's close is the end token" (Parser_basics.matching_close (state_of "[a, b") = 4);
  check "a close of any kind closes the innermost open bracket, as the Roc counts" (Parser_basics.matching_close (state_of "(a] b)") = 2);
  check "an inner bracket's close skips the outer's" (Parser_basics.matching_close (Parser_basics.next_state (state_of "[(a), b]")) = 3);
  check "a close before any open closes nothing" (Parser_basics.matching_close (Parser_basics.next_state (state_of ") (a)")) = 3);
  check "matching_close refuses a token that opens no bracket"
    (match Parser_basics.matching_close (state_of "a (b)") with _ -> false | exception Invalid_argument _ -> true);
  check "after an unclosed pattern: the end token, never past it" ((Parser_basics.after_binding (state_of "[a, b")).token_index = 4);
  check "after a closed pattern: the token past its close" ((Parser_basics.after_binding (state_of "[a] = b")).token_index = 3);
  check "a pattern assignment" (Parser_basics.is_pattern_assignment (state_of "[a] = b"));
  check "a bracket followed by another operator is no pattern assignment" (not (Parser_basics.is_pattern_assignment (state_of "[a] + b")));
  let at_end = Parser_basics.next_state (state_of "") in
  check "the next token at the end is the end token" (Parser_basics.is_end at_end && (match (Parser_basics.next_token at_end).kind with End -> true | _ -> false));
  let enclosing = Parser_basics.[ Loop_label "a"; Looping; Block_label "b"; Loop_label "a" ] in
  check "a label's number is its innermost use" (Parser_basics.label_number enclosing "a" = 2 && Parser_basics.label_number enclosing "b" = 1);
  check "a label not in force numbers 0, as in the Roc" (Parser_basics.label_number enclosing "c" = 0);
  check "`var` is refused with its reason" (Parser_basics.unsupported_word "var" = Some "unsupported: `var` (use `let` or `const`)");
  check "`let` is no unsupported word" (Parser_basics.unsupported_word "let" = None);
  (* NumberText against JavaScript's Number#toString. *)
  List.iter
    (fun (number, text) -> check (Printf.sprintf "Number#toString of %h is %s" number text) (Number_text.number_text number = text))
    [ (0., "0"); (-0., "0"); (Float.nan, "NaN"); (Float.infinity, "Infinity"); (Float.neg_infinity, "-Infinity");
      (100., "100"); (1.5, "1.5"); (-1.5, "-1.5"); (0.1, "0.1"); (123.456, "123.456"); (0.000001, "0.000001");
      (1e-7, "1e-7"); (1.23e-18, "1.23e-18"); (1e21, "1e+21"); (123456789012345680000., "123456789012345680000");
      (1.5e300, "1.5e+300"); (5e-324, "5e-324"); (1.7976931348623157e308, "1.7976931348623157e+308") ];
  (* ScopeLayout's redeclarations, each beside its near miss. *)
  let names_of text =
    match Parser.unresolved_program text with
    | Ok program -> (match program.scope with Some declared -> String.concat "," declared.names | None -> "")
    | Error (fault : Lexer.fault) -> "fault: " ^ fault.why
  in
  check "names in declaration order" (names_of "let a = 1; function f() {} const b = 2;" = "a,f,b");
  check "a function declared twice is one name" (names_of "function f() {} function f() {}" = "f");
  check "a function after a `let` of its name is refused"
    (names_of "let f = 1; function f() {}" = "fault: SyntaxError: Identifier 'f' has already been declared");
  check "a `let` after a function of its name is refused"
    (names_of "function f() {} let f = 1;" = "fault: SyntaxError: Identifier 'f' has already been declared");
  check "a destructured name declared twice is refused" (names_of "let [a, b] = c; let a = 1;" = "fault: SyntaxError: Identifier 'a' has already been declared");
  check "the first repeated name" (Scope_layout.repeated_name [ "a"; "b"; "b"; "a" ] = Some "b");
  check "no name repeated" (Scope_layout.repeated_name [ "a"; "b" ] = None);
  (* ClassDesugaring's refusals, each beside its accepted near miss. *)
  let parse_fault text = match Parser.unresolved_program text with Ok _ -> "parsed" | Error (fault : Lexer.fault) -> fault.why in
  check "two classes of one name are refused" (parse_fault "class A {} class A {}" = "unsupported: two classes named `A`");
  check "two classes of two names parse" (parse_fault "class A {} class B {}" = "parsed");
  check "a derived constructor without super(...) is refused"
    (parse_fault "class A {} class B extends A { constructor() { this.x = 1; } }" = "unsupported: a derived class's constructor without `super(...)`");
  check "a derived constructor calling super(...) first parses" (parse_fault "class A {} class B extends A { constructor() { super(); this.x = 1; } }" = "parsed");
  check "a constructor returning a value is refused" (parse_fault "class A { constructor() { return 1; } }" = "unsupported: a constructor that returns a value");
  check "a constructor's bare return parses" (parse_fault "class A { constructor() { return; } }" = "parsed");
  check "super.m of a method the parent has parses" (parse_fault "class A { m() {} } class B extends A { m() { return super.m(); } }" = "parsed");
  check "super.m of a method the parent lacks is refused"
    (parse_fault "class A { m() {} } class B extends A { n() { return super.n(); } }" = "unsupported: `super.n`, which no parent class has");
  check "extends of a class not declared above is refused" (parse_fault "class B extends A {}" = "unsupported: `extends` of anything but a class declared above");
  (* The review's gaps. *)
  (* F5: a position's offset is its byte, counted from 0, beside its line
     and column; a fault's too. *)
  check "the offset of `bc` in \"a\\n  bc\" is 4, on line 2, column 3"
    (match Lexer.tokens "a\n  bc" with
     | Ok [ _; second; _ ] -> second.position = { line = 2; column = 3; offset = 4; origin = Written }
     | Ok _ | Error _ -> false);
  check "End's offset is the text's length"
    (match Lexer.tokens "a\n  bc" with Ok [ _; _; ended ] -> ended.position.offset = 6 | Ok _ | Error _ -> false);
  check "a lexer fault's offset is its byte"
    (match Lexer.tokens "a\n \xc3\xa9" with Ok _ -> false | Error fault -> fault.position = { line = 2; column = 2; offset = 3; origin = Written });
  (* F1: a parameter's written position, and the desugaring's positions
     Desugared at the class keyword, a written method's own parameter
     staying Written. *)
  let functions_of text =
    match Parser.unresolved_program text with
    | Ok { statements = [ Ast.Expression (Ast.Function f) ] ; _ } -> Some f
    | _ -> None
  in
  check "an arrow's lone parameter is at its name, Written"
    (match functions_of "(ab => ab);" with
     | Some { parameters = { names = [ { name = "ab"; position } ]; _ }; _ } -> position = { line = 1; column = 2; offset = 1; origin = Written }
     | _ -> false);
  check "a destructured parameter's names each at its own token"
    (match functions_of "(function ([a, { k: b }]) {});" with
     | Some { parameters = { names = [ a; b ]; _ }; _ } -> a.position.offset = 12 && b.position.offset = 20 && a.position.origin = Written
     | _ -> false);
  let class_declarators text =
    match Parser.unresolved_program text with Ok { statements = [ Ast.Declare (_, declarators) ]; _ } -> declarators | _ -> []
  in
  check "a class's maker and its `this` parameter are Desugared at `class`"
    (match class_declarators "class A { m(x) {} }" with
     | [ table; construct; maker ] ->
       table.position = { line = 1; column = 1; offset = 0; origin = Desugared }
       && (match construct.init with
           | Some (Function { parameters = { names = [ this ]; _ }; position; _ }) -> this.name = "this" && this.position.origin = Desugared && position.origin = Desugared
           | _ -> false)
       && (match maker.init with Some (Function { position; _ }) -> position.origin = Desugared | _ -> false)
     | _ -> false);
  check "near miss: a written method's own parameter stays Written, after the desugared `this`"
    (match class_declarators "class A { m(x) {} }" with
     | [ table; _; _ ] -> (
       match table.init with
       | Some (Object_lit ([ Field { value = Function { parameters = { names = [ this; x ]; _ }; _ }; _ } ], _)) ->
         this.position.origin = Desugared && x.position = { line = 1; column = 13; offset = 12; origin = Written }
       | _ -> false)
     | _ -> false);
  (* F6: a node's span, its first token to its last; a Binary's starts at
     its level's first token, a leading `(` included. *)
  let expression_of text =
    match Parser.unresolved_program text with Ok { statements = [ Ast.Expression e ]; _ } -> Some e | _ -> None
  in
  check "`(a) + b;`: the Binary spans its `(` to `b`"
    (match expression_of "(a) + b;" with Some (Binary { operator = Add; span; _ }) -> span = { start_offset = 0; end_offset = 7 } | _ -> false);
  check "near miss: in `c * (a + b);` the inner Binary starts at `a`, its own level's first token, not at `(`"
    (match expression_of "c * (a + b);" with
     | Some (Binary { operator = Multiply; right = Binary { operator = Add; span = inner; _ }; span = outer; _ }) ->
       inner = { start_offset = 5; end_offset = 10 } && outer = { start_offset = 0; end_offset = 11 }
     | _ -> false);
  check "`f(x).y;`: the Member spans the Call and its key"
    (match expression_of "f(x).y;" with
     | Some (Member { receiver = Call { span = call; _ }; key = "y"; span = member; _ }) -> call = { start_offset = 0; end_offset = 4 } && member = { start_offset = 0; end_offset = 6 }
     | _ -> false);
  check "`x++;`: the postfix Update ends past its `++`"
    (match expression_of "x++;" with Some (Update { span; _ }) -> span = { start_offset = 0; end_offset = 3 } | _ -> false);
  (* F7: a local slot's binding is its declaration's, the same at every
     read of it and below the program's count. *)
  check "F7: `x` read before and after a block that shadows it is one binding; the block's `x` is another"
    (match Front_end.resolved_program "let x = 1; x; { let x = 2; x; } x;" Ast.Core with
     | Ok
         { tree =
             { statements =
                 [ _; Expression (Name (_, Local { binding = before; _ }, _));
                   Block_statement { statements = [ _; Expression (Name (_, Local { binding = inner; _ }, _)) ]; _ };
                   Expression (Name (_, Local { binding = after; _ }, _)) ];
               _ };
           binding_count } ->
       before = after && inner <> before && Binding.to_int before < binding_count && Binding.to_int inner < binding_count
     | _ -> false);
  check "near miss: a function's read of an outer `y` is its declaration's binding; a parameter `y` is its own, its function's base"
    (match Front_end.resolved_program "let y = 1; function f() { return y; } function g(y) { return y; } y;" Ast.Core with
     | Ok
         { tree =
             { statements =
                 [ _;
                   Function_declaration { definition = { statements = [ Return (Name (_, Local { hops = 1; binding = captured; _ }, _)) ]; _ }; _ };
                   Function_declaration { definition = { statements = [ Return (Name (_, Local { hops = 0; binding = parameter; _ }, _)) ]; base; _ }; _ };
                   Expression (Name (_, Local { binding = outer; _ }, _)) ];
               _ };
           _ } ->
       captured = outer && parameter <> outer && parameter = Binding.nth base 0
     | _ -> false);
  check "a fault's position: the second `A` of `class A {} class A {}`"
    (match Parser.unresolved_program "class A {} class A {}" with
     | Error fault -> fault.position = { line = 1; column = 18; offset = 17; origin = Written }
     | Ok _ -> false);
  check "a parameter's name declared again by `let` is refused"
    (parse_fault "function f(a) { let a = 1; }" = "SyntaxError: Identifier 'a' has already been declared");
  check "a parameter's name declared again by a function parses" (parse_fault "function f(a) { function a() {} }" = "parsed");
  check "Number#toString of 1e17" (Number_text.number_text 1e17 = "100000000000000000");
  let tokens = match Lexer.tokens "a" with Ok tokens -> tokens | Error _ -> [] in
  check "the parser starts on tokens that end with End" (Parser_basics.is_end (Parser_basics.next_state (Parser_basics.start tokens ~class_names:[])));
  check "tokens without End are refused"
    (match Parser_basics.start (List.filter (fun (token : Lexer.token) -> token.kind <> End) tokens) ~class_names:[] with _ -> false | exception Invalid_argument _ -> true);
  (* The parser's fault boundary: a fault raised deep in the parse comes out
     of Parser.unresolved_program as its result, with its text and
     position, and no exception escapes. Each refusal beside its accepted
     near miss. *)
  let outcome text =
    match Parser.unresolved_program text with
    | Ok _ -> "parsed"
    | Error (fault : Lexer.fault) -> Printf.sprintf "%d:%d %s" fault.position.line fault.position.column fault.why
    | exception escaped -> "escaped: " ^ Printexc.to_string escaped
  in
  let check_outcome name text expected =
    let actual = outcome text in
    check (Printf.sprintf "%s (%s gave %s)" name text actual) (actual = expected)
  in
  check_outcome "a name declared twice in a loop's block" "while (x) { let a = 1; let a = 2; }"
    "1:28 SyntaxError: Identifier 'a' has already been declared";
  check_outcome "a name declared once and assigned in a loop's block" "while (x) { let a = 1; a = 2; }" "parsed";
  check_outcome "two defaults in a switch inside a function expression" "let f = function () { switch (x) { default: default: } };"
    "1:45 SyntaxError: More than one default clause in switch statement";
  check_outcome "a case and a default in a switch inside a function expression" "let f = function () { switch (x) { case 1: default: } };" "parsed";
  check_outcome "a break in an arrow function inside a loop" "while (x) { (() => { break; })(); }" "1:22 SyntaxError: Illegal break statement";
  check_outcome "a break in a loop in an arrow function" "while (x) { (() => { while (y) { break; } })(); }" "parsed";
  check_outcome "a try with neither catch nor finally" "try {} x();" "1:8 SyntaxError: Missing catch or finally after try";
  check_outcome "a try with finally" "try {} finally {} x();" "parsed";
  check_outcome "a do loop without its while" "do x(); until (y);" "1:9 expected `while` after a `do` loop's body";
  check_outcome "a do loop with its while" "do x(); while (y);" "parsed";
  check_outcome "a block that never ends" "{ let a = 1;" "1:13 a block that never ends (expected `}`)";
  check_outcome "a block that ends" "{ let a = 1; }" "parsed";
  check_outcome "a catch binding declared again in its block" "try {} catch (e) { let e = 1; }" "1:8 SyntaxError: Identifier 'e' has already been declared";
  check_outcome "a catch binding assigned in its block" "try {} catch (e) { e = 1; }" "parsed";
  check_outcome "a label declared twice" "a: a: while (x) {}" "1:4 SyntaxError: Label 'a' has already been declared";
  check_outcome "two labels" "a: b: while (x) { continue a; }" "parsed";
  check_outcome "a for-of binding repeated" "for (const [a, a] of x) {}" "1:12 SyntaxError: Identifier 'a' has already been declared";
  check_outcome "a for-of binding" "for (const [a, b] of x) {}" "parsed";
  check_outcome "a whole power spelled with a decimal point" "x = 2 ** 3.0;" "1:10 `**` takes a whole number spelled as an integer: write `3`, with no decimal point or exponent";
  check_outcome "a whole power spelled as an integer" "x = 2 ** 3;" "parsed";
  check_outcome "the comma operator in a call's argument" "f((a, b));" "1:5 unsupported: the comma operator";
  check_outcome "two arguments" "f(a, b);" "parsed";
  check_outcome "a hole in an array" "x = [1, , 2];" "1:9 unsupported: holes in an array (`,,`), or a missing item";
  check_outcome "an array without a hole" "x = [1, 2];" "parsed";
  check_outcome "a parameter named twice in an arrow function" "let f = (a, [b, a]) => a;" "1:13 unsupported: two parameters named `a`";
  check_outcome "two parameters in an arrow function" "let f = (a, [b, c]) => a;" "parsed";
  check_outcome "a call assigned to" "f() = 1;" "1:1 this can't be assigned to";
  check_outcome "a member assigned to" "f().x = 1;" "parsed";
  check_outcome "an unclosed template substitution" "x = `a${b c}`;" "1:11 expected `}` to close a template's `${`, found `c`";
  check_outcome "a closed template substitution" "x = `a${b}c`;" "parsed";
  check_outcome "two constructors" "class A { constructor() {} constructor() {} }" "1:28 SyntaxError: A class may only have one constructor";
  check_outcome "a constructor and a method" "class A { constructor() {} m() {} }" "parsed";
  check_outcome "two static methods of one name" "class A { static m() {} static m() {} }" "1:32 unsupported: two static methods named `m`";
  check_outcome "a static and an instance method of one name" "class A { static m() {} m() {} }" "parsed";
  check_outcome "super(...) twice" "class A {} class B extends A { constructor() { super(); super(); } }" "1:57 unsupported: `super(...)` called twice";
  check_outcome "this before super(...)" "class A {} class B extends A { constructor() { this.x = 1; super(); } }" "1:60 unsupported: `this` before `super(...)`";
  check_outcome "this outside a class" "function f() { return this; }" "1:23 unsupported: `this` outside a class's constructor and methods";
  check_outcome "this in a method" "class A { m() { return this; } }" "parsed";
  check_outcome "a static method assigned to" "class A { static m() {} } A.m = 1;" "1:27 unsupported: assigning to a class's static method or to `super`'s";
  check_outcome "a static method called" "class A { static m() {} } A.m();" "parsed";
  check_outcome "an exponent without digits" "x = 1e+;" "1:5 a number whose exponent has no digits";
  check_outcome "an exponent with digits" "x = 1e+5 + .5;" "parsed";
  check_outcome "a binary number" "x = 0b1;" "1:5 unsupported: an octal or binary number";
  check_outcome "a hexadecimal number" "x = 0x1F;" "parsed";
  check_outcome "a numeric separator" "x = 1_000;" "1:5 unsupported: a numeric separator or a BigInt";
  check_outcome "a name after a number" "x = 3in;" "1:5 a name straight after a number";
  (* `/` is division or a regular expression's start by where it stands,
     never by the token before it: the lexer reads every `/` as a
     punctuator, the parser's binary level takes it after an operand, and
     only an operand's start (Parser's primary) refuses it as a regular
     expression. So `}` is decided by the grammar: a block's ends a
     statement, an object literal's ends an operand. Each division beside
     its near miss, the same `/` where an operand starts. *)
  let divides text =
    match Front_end.resolved_program text Ast.Core with
    | Error (fault : Lexer.fault) -> Printf.sprintf "%d:%d %s" fault.position.line fault.position.column fault.why
    | Ok program ->
      let printed = String.split_on_char '\n' (Ast_lines.program_lines (Ok program)) in
      let is_divide line = match String.split_on_char '\t' line with [ "a"; _; "1"; "Divide" ] -> true | _ -> false in
      if List.exists is_divide printed then "divides" else "no division"
  in
  let check_divides name text = check (Printf.sprintf "division: %s (%s gave %s)" name text (divides text)) (divides text = "divides") in
  let regex = "unsupported: regular expressions" in
  check_divides "after a name" "a/b;";
  check_divides "after a number" "1/2;";
  check_divides "after a number, before a call" "1/Number(x);";
  check_divides "after a call" "f()/2;";
  check_divides "after an index" "a[0]/2;";
  check_divides "after a postfix ++" "x++/2;";
  check_divides "after a postfix --" "x--/2;";
  check_divides "after a string's member" "\"s\".length/2;";
  check_divides "after a string" "x = \"s\"/2;";
  check_divides "after a template" "x = `t`/2;";
  check_divides "after a template's tail" "x = `t${a}`/2;";
  check_divides "after a parenthesis" "(a)/2;";
  check_divides "after an object literal's }" "x = {}/2;";
  check_divides "after a newline" "x = a\n/2;";
  check_divides "twice" "x = 1/a/2;";
  check_outcome "a regex after (" "f(/a/);" ("1:3 " ^ regex);
  check_outcome "a regex after =" "x = /a/;" ("1:5 " ^ regex);
  check_outcome "a regex after return" "function f() { return /a/; }" ("1:23 " ^ regex);
  check_outcome "a regex after ," "f(1, /a/);" ("1:6 " ^ regex);
  check_outcome "a regex after typeof" "x = typeof /a/;" ("1:12 " ^ regex);
  check_outcome "a regex after +" "x = 1 + /a/;" ("1:9 " ^ regex);
  check_outcome "a regex after a block's }" "{}\n/a/;" ("2:1 " ^ regex);
  check_outcome "a regex after an if's block" "if (x) {}\n/a/;" ("2:1 " ^ regex);
  (* Refusals no oracle holds, each beside its accepted near miss. *)
  check_outcome "a rest parameter before another" "function f(...a, b) {}" "1:16 SyntaxError: Rest parameter must be last formal parameter";
  check_outcome "a rest parameter last" "function f(a, ...b) {}" "parsed";
  (* Parser.function_name, the one home of a function's `*` and name checks,
     from a declaration and from an expression. *)
  check_outcome "a generator declared" "function* f() {}" "1:9 unsupported: generators";
  check_outcome "a function declared" "function f() {}" "parsed";
  check_outcome "a generator expression" "x = function* () {};" "1:13 unsupported: generators";
  check_outcome "a function expression" "x = function () {};" "parsed";
  check_outcome "a function declaration without a name" "function () {}" "1:10 a function declaration without a name";
  check_outcome "a function expression named by a reserved word" "x = function if() {};" "1:14 `if` is a reserved word, not a function's name";
  check_outcome "a function expression named" "x = function g() {};" "parsed";
  check_outcome "a function declaration named by a reserved word" "function if() {}" "1:10 `if` is a reserved word, not a function's name";
  check_outcome "a rest element before another" "let [...a, b] = c;" "1:10 SyntaxError: Rest element must be last element";
  check_outcome "a rest element last" "let [b, ...a] = c;" "parsed";
  check_outcome "an object rest of a pattern" "({...[a]} = x);" "1:6 SyntaxError: `...` must be followed by an assignable reference in assignment contexts";
  check_outcome "an object rest of a name" "({...a} = x);" "parsed";
  check_outcome "a destructuring declaration without a value" "let [a];" "1:8 SyntaxError: Missing initializer in destructuring declaration";
  check_outcome "a destructuring declaration with a value" "let [a] = b;" "parsed";
  check_outcome "a const without a value" "const a;" "1:8 a `const` without a value";
  check_outcome "a const with a value" "const a = 1;" "parsed";
  check_outcome "a newline after throw" "throw\nx;" "2:1 SyntaxError: Illegal newline after throw";
  check_outcome "a throw on one line" "throw x;" "parsed";
  check_outcome "continue to a block's label" "a: { continue a; }" "1:6 SyntaxError: Illegal continue statement: 'a' does not denote an iteration statement";
  check_outcome "continue to a loop's label" "a: while (x) { continue a; }" "parsed";
  check_outcome "break to an undefined label" "break b;" "1:1 SyntaxError: Undefined label 'b'";
  check_outcome "break to a block's label" "b: { break b; }" "parsed";
  check_outcome "instanceof of a name no class has" "x instanceof Foo;" "1:3 unsupported: `instanceof` of anything but a class's name";
  check_outcome "instanceof of a class" "class Foo {} x instanceof Foo;" "parsed";
  check_outcome "for ... in" "for (let k in o) {}" "1:6 unsupported: `for ... in` (use `for ... of` over Object.keys)";
  check_outcome "for ... of" "for (let k of o) {}" "parsed";
  check_outcome "new.target" "new.target;" "1:4 unsupported: `new.target`";
  check_outcome "new of a name" "new Foo();" "parsed";
  check_outcome "a tagged template" "f`x`;" "1:2 unsupported: tagged templates";
  check_outcome "a template as an argument" "f(`x`);" "parsed";
  check_outcome "an operator after ?." "a?.+b;" "1:4 expected a property's name, `[` or `(` after `?.`, found `+`";
  check_outcome "a name after ?." "a?.b;" "parsed";
  check_outcome "__proto__: in an object literal" "({__proto__: 1});" "1:3 unsupported: `__proto__:` in an object literal, which sets the object's prototype";
  check_outcome "another key in an object literal" "({proto: 1});" "parsed";
  check_outcome "a getter in an object literal" "({ get x() {} });" "1:4 unsupported: getters, setters and async methods";
  check_outcome "a property named get" "({ get: 1 });" "parsed";
  check_outcome "super in a static method" "class A { static m() { super.m(); } }" "1:24 unsupported: `super` in a static method";
  check_outcome "super.m in a derived class's method" "class A { m() {} } class B extends A { m() { super.m(); } }" "parsed";
  check_outcome "super.m in a constructor" "class A {} class B extends A { constructor() { super.m(); } }" "1:48 unsupported: `super.method` in a constructor";
  check_outcome "super() in a constructor" "class A {} class B extends A { constructor() { super(); } }" "parsed";
  check_outcome "a class that never ends" "class A {" "1:10 a class that never ends (expected `}`)";
  check_outcome "a class that ends" "class A {}" "parsed";
  (* `extends` reads the classes in scope (the port's own refusal). *)
  let out_of_scope = "unsupported: `extends A`, a class declared in a block, a switch or a function that has ended (declare it in this scope or one around it)" in
  check_outcome "extends of a class declared in a function that has ended" "function f() { class A {} } class B extends A {}" ("1:45 " ^ out_of_scope);
  check_outcome "extends of a class declared in a block that has ended" "{ class A {} } class B extends A {}" ("1:32 " ^ out_of_scope);
  check_outcome "extends of a class declared earlier in the same scope" "function f() { class A {} class B extends A {} }" "parsed";
  check_outcome "extends of a class declared earlier in an enclosing scope" "class A {} function f() { class B extends A {} }" "parsed";
  (* A type argument on `new` in plain JavaScript (the port's own refusal),
     at its `<`; kava's reader reads a Map's or a Set's first. *)
  let type_argument = "a type argument on `new` is kava's, read in a .kava file; JavaScript reads `new Set<i64>(xs)` as the comparisons `(new Set < i64) > (xs)`" in
  check_outcome "a type argument on new" "const s = new Set<i64>([1]);" ("1:18 " ^ type_argument);
  check_outcome "new's instance compared, in parentheses" "const b = (new Set) < 3;" "parsed";
  check_outcome "new's instance compared, after its arguments" "const b = new Set() < 3;" "parsed";
  check_outcome "a function as an if's lone body" "if (x) function f() {}" "1:8 unsupported: a function declared as the lone body of `if`, `while` or `for` (put it in a block)";
  check_outcome "a function in an if's block" "if (x) { function f() {} }" "parsed";
  check_outcome "loose equality" "x == y;" "1:3 unsupported: loose equality, use `===` or `!==` (`==`)";
  check_outcome "strict equality" "x === y;" "parsed";
  check_outcome "in" "\"a\" in o;" "1:5 unsupported: `in`";
  check_outcome "plus" "\"a\" + o;" "parsed";
  check_outcome "the lexer's fault, before the parse" "let s = \"open;" "1:9 a string that never ends";
  check_outcome "a class named twice, before the parse" "class A {} class A {}" "1:18 unsupported: two classes named `A`";
  (* Resolve's slots, read from the printed tree: the last read or write of
     a name. The oracles are written with the core library alone, so the
     canvas's names have no oracle (docs/GATES.md). *)
  let slot_of library text name =
    match Front_end.resolved_program text library with
    | Error (fault : Lexer.fault) -> "fault: " ^ fault.why
    | Ok program ->
      let printed = Array.of_list (String.split_on_char '\n' (Ast_lines.program_lines (Ok program))) in
      let found = ref "none" in
      Array.iteri
        (fun i line ->
          match String.split_on_char '\t' line with
          | [ "a"; id; "1"; text ] when text = name && i + 1 < Array.length printed -> (
            match String.split_on_char '\t' printed.(i + 1) with
            | "a" :: next :: "2" :: slot when next = id -> found := String.concat " " slot
            | _ -> ())
          | _ -> ())
        printed;
      !found
  in
  check "a canvas name in a canvas program is global, after the core's" (slot_of Ast.Canvas "fill;" "fill" = "Global 20");
  check "a canvas name in a core program is undeclared" (slot_of Ast.Core "fill;" "fill" = "Undeclared");
  check "a core name is global" (slot_of Ast.Core "console;" "console" = "Global 0");
  check "a name one function out is one hop away" (slot_of Ast.Core "let a = 1; function f(p) { return a; }" "a" = "Local 1 0");
  check "a parameter of its name shadows it" (slot_of Ast.Core "let a = 1; function f(a) { return a; }" "a" = "Local 0 0");
  check "a local shadows a global" (slot_of Ast.Core "let console = 1; console;" "console" = "Local 0 0");
  check "a block without names is no scope" (slot_of Ast.Core "let a = 1; { a; }" "a" = "Local 0 0");
  check "a block with names is a scope" (slot_of Ast.Core "let a = 1; { let b = 2; a; }" "a" = "Local 1 0");
  check "a for-of's iterable is read outside the loop's scope" (slot_of Ast.Core "let a = 1; for (const b of a) {}" "a" = "Local 0 0");
  check "a for-of's body is read inside it" (slot_of Ast.Core "let a = 1; for (const b of c) { a; }" "a" = "Local 1 0");
  (* An index counts a scope's names in order, parameters first. A repeated
     name would leave a gap after it (frame keeps a name's first index), but
     the parser refuses every repetition it was tried with (parameters,
     patterns, catch bindings, lets) and ScopeLayout keeps a hoisted
     function's name once, so no test can reach that rule. *)
  check "a local after two parameters is the third name" (slot_of Ast.Core "function f(p, q) { let r = 1; return r; }" "r" = "Local 0 2");
  check "the second parameter is the second name" (slot_of Ast.Core "function f(p, q) { let r = 1; return q; }" "q" = "Local 0 1");
  check "a block that declares no name but has a pattern is a scope" (slot_of Ast.Core "let a = 1; { let [] = []; a; }" "a" = "Local 1 0");
  check "a catch with a binding is a scope" (slot_of Ast.Core "let a = 1; try {} catch (e) { a; }" "a" = "Local 1 0");
  check "a catch without one is no scope" (slot_of Ast.Core "let a = 1; try {} catch { a; }" "a" = "Local 0 0");
  check "a for loop is a scope, even with no names" (slot_of Ast.Core "let a = 1; for (;;) { a; }" "a" = "Local 1 0");
  check "a while loop is no scope" (slot_of Ast.Core "let a = 1; while (x) { a; }" "a" = "Local 0 0");
  check "a switch whose cases declare is a scope" (slot_of Ast.Core "let a = 1; switch (x) { case 1: let b = 2; a; }" "a" = "Local 1 0");
  check "a switch whose cases declare nothing is no scope" (slot_of Ast.Core "let a = 1; switch (x) { case 1: a; }" "a" = "Local 0 0");
  (* A function declaration's own slot: its name looked up where it is
     declared, outside its own scope. The printer writes it as the
     declaration's second field, after the definition. *)
  let declaration_slot text name =
    match Front_end.resolved_program text Ast.Core with
    | Error (fault : Lexer.fault) -> "fault: " ^ fault.why
    | Ok program ->
      let printed = Array.of_list (String.split_on_char '\n' (Ast_lines.program_lines (Ok program))) in
      let field i = String.split_on_char '\t' printed.(i) in
      let found = ref "none" in
      Array.iteri
        (fun i line ->
          match String.split_on_char '\t' line with
          | [ "n"; _; _; "FunctionDeclaration" ] when i + 2 < Array.length printed -> (
            match (field (i + 1), field (i + 2)) with
            | [ "n"; declaration; "1"; "FunctionDefinition" ], [ "a"; _; "name"; named ] when named = name ->
              Array.iter
                (fun later -> match String.split_on_char '\t' later with "a" :: id :: "2" :: slot when id = declaration -> found := String.concat " " slot | _ -> ())
                printed
            | _ -> ())
          | _ -> ())
        printed;
      !found
  in
  check "a function declaration's slot is read where it is declared" (declaration_slot "let a = 1; function f(p) {}" "f" = "Local 0 1");
  check "a nested one's slot is in its enclosing function" (declaration_slot "let a = 1; function f(p) { function g() {} }" "g" = "Local 0 1");
  (* The lexer's tokens, every field: what the token oracle held before it
     retired (docs/GATES.md). A tree shows a token's kind and spelling only
     through the node it builds, and never a token's line break before it
     or a template head's or middle's substitution place. Each beside its
     near miss. A token's end_offset is not printed here: gate 3's token
     invariants hold it to its span on every input, and the end offsets
     below hold its cases. *)
  let token_text ({ kind; position; before; end_offset = _ } : Lexer.token) =
    let place_text (place : Lexer.source_position) = Printf.sprintf "%d:%d" place.line place.column in
    let kind_text =
      match kind with
      (* %.17g reads back exactly, so no two numbers print alike. *)
      | Number (value, Integer) -> Printf.sprintf "Number %.17g Integer" value
      | Number (value, Decimal) -> Printf.sprintf "Number %.17g Decimal" value
      | Text text -> "Text " ^ String.escaped text
      | Name text -> "Name " ^ text
      | Punct text -> "Punct " ^ text
      | Template_whole text -> "Whole " ^ text
      | Template_head (text, substitution_place) -> "Head " ^ text ^ " substitution place " ^ place_text substitution_place
      | Template_middle (text, substitution_place) -> "Middle " ^ text ^ " substitution place " ^ place_text substitution_place
      | Template_tail text -> "Tail " ^ text
      | End -> "End"
    in
    let before_text = match before with Same_line -> "" | New_line -> " newline" in
    Printf.sprintf "%s at %s%s" kind_text (place_text position) before_text
  in
  let tokens_text text =
    match Lexer.tokens text with
    | Ok tokens -> String.concat ", " (List.map token_text tokens)
    | Error (fault : Lexer.fault) -> Printf.sprintf "fault %d:%d %s" fault.position.line fault.position.column fault.why
  in
  let check_tokens name text expected =
    let actual = tokens_text text in
    check (Printf.sprintf "tokens: %s (%S gave %s)" name text actual) (actual = expected)
  in
  check_tokens "an integer" "x 7" "Name x at 1:1 newline, Number 7 Integer at 1:3, End at 1:4 newline";
  check_tokens "a decimal" "x 7.5" "Name x at 1:1 newline, Number 7.5 Decimal at 1:3, End at 1:6 newline";
  check_tokens "a decimal past six digits" "x 0.1234567" "Name x at 1:1 newline, Number 0.1234567 Decimal at 1:3, End at 1:12 newline";
  check_tokens "an exponent is a decimal's spelling" "x 1e3" "Name x at 1:1 newline, Number 1000 Decimal at 1:3, End at 1:6 newline";
  check_tokens "a hexadecimal number is an integer's" "x 0x1F" "Name x at 1:1 newline, Number 31 Integer at 1:3, End at 1:7 newline";
  check_tokens "a name" "x" "Name x at 1:1 newline, End at 1:2 newline";
  check_tokens "a string of the same letter" "'x'" "Text x at 1:1 newline, End at 1:4 newline";
  check_tokens "a string's escapes" "'a\\tb\\u0041'" "Text a\\tbA at 1:1 newline, End at 1:13 newline";
  check_tokens "a string's bytes count in later columns" "'\xc3\xa9' x" "Text \\195\\169 at 1:1 newline, Name x at 1:6, End at 1:7 newline";
  check_tokens "the longest punctuation" "a >>>= b" "Name a at 1:1 newline, Punct >>>= at 1:3, Name b at 1:8, End at 1:9 newline";
  check_tokens "two punctuations, spaced" "a >> >= b" "Name a at 1:1 newline, Punct >> at 1:3, Punct >= at 1:6, Name b at 1:9, End at 1:10 newline";
  check_tokens "a template without substitutions" "`a`" "Whole a at 1:1 newline, End at 1:4 newline";
  check_tokens "a template's head and tail" "`a${b}c`" "Head a substitution place 1:3 at 1:1 newline, Name b at 1:5, Tail c at 1:6, End at 1:9 newline";
  check_tokens "a template's middle" "`a${b}c${d}e`" "Head a substitution place 1:3 at 1:1 newline, Name b at 1:5, Middle c substitution place 1:8 at 1:6, Name d at 1:10, Tail e at 1:11, End at 1:14 newline";
  check_tokens "a newline before a token" "a\nb" "Name a at 1:1 newline, Name b at 2:1 newline, End at 2:2 newline";
  check_tokens "a space before a token" "a b" "Name a at 1:1 newline, Name b at 1:3, End at 1:4 newline";
  check_tokens "a line comment ends in a newline" "a // c\nb" "Name a at 1:1 newline, Name b at 2:1 newline, End at 2:2 newline";
  check_tokens "a block comment on one line" "a /* c */ b" "Name a at 1:1 newline, Name b at 1:11, End at 1:12 newline";
  check_tokens "a block comment across lines" "a /*\n*/ b" "Name a at 1:1 newline, Name b at 2:4 newline, End at 2:5 newline";
  check_tokens "the end after trailing spaces" "a  " "Name a at 1:1 newline, End at 1:4 newline";
  check_tokens "a keyword is a name" "let" "Name let at 1:1 newline, End at 1:4 newline";
  check_tokens "a fault's position" "a 'b" "fault 1:3 a string that never ends";
  check_tokens "a closed string" "a 'b'" "Name a at 1:1 newline, Text b at 1:3, End at 1:6 newline";
  (* Each token's end_offset, the byte just past it; a gap's blanks and
     comments are no token's. *)
  let check_end_offsets name text expected =
    let actual = match Lexer.tokens text with Ok tokens -> List.map (fun (token : Lexer.token) -> token.end_offset) tokens | Error _ -> [] in
    check (Printf.sprintf "end offsets: %s (%S gave %s)" name text (String.concat " " (List.map string_of_int actual))) (actual = expected)
  in
  check_end_offsets "a name, a punctuator, a number" "ab >>>= 0x1F" [ 2; 7; 12; 12 ];
  check_end_offsets "a string's escapes count as written" "'a\\tb' x" [ 6; 8; 8 ];
  check_end_offsets "a comment after a token is not its" "a /* c */ b // d" [ 1; 11; 16 ];
  check_end_offsets "a template's head and middle end past their ${" "`a${b}c${d}e`" [ 4; 5; 9; 10; 13; 13 ];
  check_end_offsets "End's is the text's length, after trailing spaces" "a  " [ 1; 3 ];
  (* The parser's nesting limit (Parser_basics.nesting_limit), held at the
     limit and one past it: a block is one level, so N blocks parse and
     N + 1 are refused at the last `{`; `let v = ...` is two levels (the
     statement and its value), and each parenthesis one more. *)
  let limit = Parser_basics.nesting_limit in
  let too_deep = "unsupported: nesting deeper than 1000 levels (each statement or expression inside another is a level; `function () { return x; }` is two)" in
  let fault_place text =
    match Parser.unresolved_program text with Ok _ -> "parsed" | Error { why; position = { line; column } } -> Printf.sprintf "%d:%d %s" line column why
  in
  let blocks depth = String.make depth '{' ^ String.make depth '}' in
  let parens depth = "let v = " ^ String.make depth '(' ^ "1" ^ String.make depth ')' ^ ";" in
  check "blocks nested as deep as the limit parse" (fault_place (blocks limit) = "parsed");
  check "blocks nested one past the limit are refused at the last `{`"
    (fault_place (blocks (limit + 1)) = Printf.sprintf "1:%d %s" (limit + 1) too_deep);
  check "parentheses nested to the limit parse" (fault_place (parens (limit - 2)) = "parsed");
  check "parentheses nested one past the limit are refused at the token inside the last `(`"
    (fault_place (parens (limit - 1)) = Printf.sprintf "1:%d %s" (9 + limit - 1) too_deep);
  check "the limit is 1000, the refusal's text" (limit = 1000);
  Printf.printf "%d of %d checks passed\n" (!checks - !failures) !checks;
  if !failures > 0 then exit 1
