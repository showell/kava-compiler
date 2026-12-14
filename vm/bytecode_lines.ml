(* Cut over from the transpiler's output for oracles/roc/BytecodeLines.roc at commit
   f7166ccb; owned and improved by hand since (docs/PLAN.md, "The cutover,
   layer by layer"). *)

open Roc

let arguments_text (arguments : Bytecode.arguments) : Rstr.t =
(match arguments with
| Bytecode.Each (count) -> (("Each(" ^ ((U64.to_str (count))) ^ ")"))
| Bytecode.Packed (slot) -> (("Packed(" ^ ((U64.to_str (slot))) ^ ")")))

let entry_step_text (step : Bytecode.entry) : Rstr.t =
(match step with
| Bytecode.Fresh_box (slot) -> (("FreshBox(" ^ ((U64.to_str (slot))) ^ ")"))
| Bytecode.Filled_box (slot) -> (("FilledBox(" ^ ((U64.to_str (slot))) ^ ")"))
| Bytecode.Captured_box { slot = slot; capture = capture; _ } -> ((let evaluated_1 = ((U64.to_str (slot))) in
let evaluated_2 = ((U64.to_str (capture))) in
("CapturedBox(" ^ evaluated_1 ^ ", " ^ evaluated_2 ^ ")"))))

let binary_text (operator : Roc_shaped_ast.binary_operator) : Rstr.t =
(match operator with
| Roc_shaped_ast.Add -> ("Add")
| Roc_shaped_ast.Subtract -> ("Subtract")
| Roc_shaped_ast.Multiply -> ("Multiply")
| Roc_shaped_ast.Divide -> ("Divide")
| Roc_shaped_ast.Remainder -> ("Remainder")
| Roc_shaped_ast.Power -> ("Power")
| Roc_shaped_ast.Strict_equal -> ("StrictEqual")
| Roc_shaped_ast.Strict_not_equal -> ("StrictNotEqual")
| Roc_shaped_ast.Less -> ("Less")
| Roc_shaped_ast.Less_or_equal -> ("LessOrEqual")
| Roc_shaped_ast.Greater -> ("Greater")
| Roc_shaped_ast.Greater_or_equal -> ("GreaterOrEqual")
| Roc_shaped_ast.Bit_and -> ("BitAnd")
| Roc_shaped_ast.Bit_or -> ("BitOr")
| Roc_shaped_ast.Bit_exclusive_or -> ("BitExclusiveOr")
| Roc_shaped_ast.Shift_left -> ("ShiftLeft")
| Roc_shaped_ast.Shift_right -> ("ShiftRight")
| Roc_shaped_ast.Shift_right_unsigned -> ("ShiftRightUnsigned"))

let boolean_text (value : bool) : Rstr.t =
(if value then (begin
"True"
end)
else (begin
"False"
end))

let handling_text (handling : Bytecode.handling) : Rstr.t =
(match handling with
| Bytecode.Catching -> ("Catching")
| Bytecode.Finishing -> ("Finishing"))

let kind_text (kind : Bytecode.kind) : Rstr.t =
(match kind with
| Bytecode.Mutable -> ("Mutable")
| Bytecode.Fixed -> ("Fixed")
| Bytecode.Self_name -> ("SelfName"))

let quoted (text : Rstr.t) : Rstr.t =
begin
let backslashes = (Rstr.join_with ((Rstr.split_on (text) ("\\"))) ("\\\\")) in
("\"" ^ ((Rstr.join_with ((Rstr.split_on (backslashes) ("\""))) ("\\\""))) ^ "\"")
end

let quoted_list (texts : Rstr.t Rlist.t) : Rstr.t =
("[" ^ ((Rstr.join_with ((Rlist.map (texts) (quoted))) (", "))) ^ "]")

let tag_text (name : Rstr.t) (parts : Rstr.t Rlist.t) : Rstr.t =
((name) ^ "(" ^ ((Rstr.join_with (parts) (", "))) ^ ")")

let unary_text (operator : Roc_shaped_ast.unary_operator) : Rstr.t =
(match operator with
| Roc_shaped_ast.Not -> ("Not")
| Roc_shaped_ast.Negate -> ("Negate")
| Roc_shaped_ast.Plus -> ("Plus")
| Roc_shaped_ast.Type_of -> ("TypeOf")
| Roc_shaped_ast.Bit_not -> ("BitNot"))

let update_text (({ delta = delta; fixity = fixity; at = _; _ } : Bytecode.update) : Bytecode.update) : Rstr.t =
begin
let fixity_text = (match fixity with
| Roc_shaped_ast.Prefix -> ("Prefix")
| Roc_shaped_ast.Postfix -> ("Postfix")) in
(((F64.to_str (delta))) ^ ", " ^ (fixity_text))
end

(* port-suspect 4 long-function: 97 lines (Roc line 128) *)
let instruction_text (instruction : Bytecode.op) : Rstr.t =
(match instruction with
| Bytecode.Push_number (number) -> (("PushNumber(" ^ ((F64.to_str (number))) ^ ")"))
| Bytecode.Push_text (text) -> (("PushText(" ^ ((quoted (text))) ^ ")"))
| Bytecode.Push_boolean (value) -> (("PushBoolean(" ^ ((boolean_text (value))) ^ ")"))
| Bytecode.Push_null -> ("PushNull")
| Bytecode.Push_undefined -> ("PushUndefined")
| Bytecode.Pop -> ("Pop")
| Bytecode.Duplicate -> ("Duplicate")
| Bytecode.Duplicate_pair -> ("DuplicatePair")
| Bytecode.Nip -> ("Nip")
| Bytecode.Swap -> ("Swap")
| Bytecode.Rotate -> ("Rotate")
| Bytecode.Load_local (slot) -> (("LoadLocal(" ^ ((U64.to_str (slot))) ^ ")"))
| Bytecode.Store_local (slot) -> (("StoreLocal(" ^ ((U64.to_str (slot))) ^ ")"))
| Bytecode.Set_local (slot) -> (("SetLocal(" ^ ((U64.to_str (slot))) ^ ")"))
| Bytecode.Load_boxed (named) -> ((let evaluated_1 = ((U64.to_str ((named : Bytecode.named).slot))) in
let evaluated_2 = ((quoted ((named : Bytecode.named).name))) in
("LoadBoxed(" ^ evaluated_1 ^ ", " ^ evaluated_2 ^ ")")))
| Bytecode.Peek_boxed (slot) -> (("PeekBoxed(" ^ ((U64.to_str (slot))) ^ ")"))
| Bytecode.Store_boxed (assigned) -> ((tag_text ("StoreBoxed") ((let evaluated_1 = (U64.to_str ((assigned : Bytecode.assigned).slot)) in
let evaluated_2 = (quoted ((assigned : Bytecode.assigned).name)) in
(Rlist.of_list [ evaluated_1; evaluated_2; (kind_text ((assigned : Bytecode.assigned).kind)) ])))))
| Bytecode.Set_boxed (slot) -> (("SetBoxed(" ^ ((U64.to_str (slot))) ^ ")"))
| Bytecode.New_box (slot) -> (("NewBox(" ^ ((U64.to_str (slot))) ^ ")"))
| Bytecode.Copy_box (slot) -> (("CopyBox(" ^ ((U64.to_str (slot))) ^ ")"))
| Bytecode.Load_builtin (place) -> (("LoadBuiltin(" ^ ((U64.to_str (place))) ^ ")"))
| Bytecode.Missing_name { name = name; at = _; _ } -> (("MissingName(" ^ ((quoted (name))) ^ ")"))
| Bytecode.Throw_unready { name = name; at = _; _ } -> (("ThrowUnready(" ^ ((quoted (name))) ^ ")"))
| Bytecode.Throw_constant (_) -> ("ThrowConstant")
| Bytecode.Refuse (why) -> (("Refuse(" ^ ((quoted (why))) ^ ")"))
| Bytecode.Append_local { slot = slot; at = _; _ } -> (("AppendLocal(" ^ ((U64.to_str (slot))) ^ ")"))
| Bytecode.Update_local { slot = slot; step = step; _ } -> ((let evaluated_1 = ((U64.to_str (slot))) in
let evaluated_2 = ((update_text (step))) in
("UpdateLocal(" ^ evaluated_1 ^ ", " ^ evaluated_2 ^ ")")))
| Bytecode.Update_boxed { slot = slot; name = name; kind = kind; step = step; _ } -> ((tag_text ("UpdateBoxed") ((let evaluated_1 = (U64.to_str (slot)) in
let evaluated_2 = (quoted (name)) in
let evaluated_4 = (update_text (step)) in
(Rlist.of_list [ evaluated_1; evaluated_2; (kind_text (kind)); evaluated_4 ])))))
| Bytecode.Update_fixed (_) -> ("UpdateFixed")
| Bytecode.Update_property { key = key; step = step; _ } -> ((let evaluated_1 = ((quoted (key))) in
let evaluated_2 = ((update_text (step))) in
("UpdateProperty(" ^ evaluated_1 ^ ", " ^ evaluated_2 ^ ")")))
| Bytecode.Update_index (step) -> (("UpdateIndex(" ^ ((update_text (step))) ^ ")"))
| Bytecode.Unary (operator, _) -> (("Unary(" ^ ((unary_text (operator))) ^ ")"))
| Bytecode.Binary (operator, _) -> (("Binary(" ^ ((binary_text (operator))) ^ ")"))
| Bytecode.Template_part (text, _) -> (("TemplatePart(" ^ ((quoted (text))) ^ ")"))
| Bytecode.Jump (count) -> (("Jump(" ^ ((U64.to_str (count))) ^ ")"))
| Bytecode.Loop (count) -> (("Loop(" ^ ((U64.to_str (count))) ^ ")"))
| Bytecode.Jump_if_false (count) -> (("JumpIfFalse(" ^ ((U64.to_str (count))) ^ ")"))
| Bytecode.Skip_if_falsy (count) -> (("SkipIfFalsy(" ^ ((U64.to_str (count))) ^ ")"))
| Bytecode.Skip_if_truthy (count) -> (("SkipIfTruthy(" ^ ((U64.to_str (count))) ^ ")"))
| Bytecode.Skip_if_defined (count) -> (("SkipIfDefined(" ^ ((U64.to_str (count))) ^ ")"))
| Bytecode.Skip_if_not_undefined (count) -> (("SkipIfNotUndefined(" ^ ((U64.to_str (count))) ^ ")"))
| Bytecode.Jump_if_same (count) -> (("JumpIfSame(" ^ ((U64.to_str (count))) ^ ")"))
| Bytecode.Short_if_nullish (count) -> (("ShortIfNullish(" ^ ((U64.to_str (count))) ^ ")"))
| Bytecode.Make_array { count = count; at = _; _ } -> (("MakeArray(" ^ ((U64.to_str (count))) ^ ")"))
| Bytecode.New_array -> ("NewArray")
| Bytecode.Append_item -> ("AppendItem")
| Bytecode.Append_spread (_) -> ("AppendSpread")
| Bytecode.New_object -> ("NewObject")
| Bytecode.New_instance (names) -> (("NewInstance(" ^ ((quoted_list (names))) ^ ")"))
| Bytecode.Instance_of (name) -> (("InstanceOf(" ^ ((quoted (name))) ^ ")"))
| Bytecode.Set_field (key) -> (("SetField(" ^ ((quoted (key))) ^ ")"))
| Bytecode.Spread_fields (_) -> ("SpreadFields")
| Bytecode.Get_property (key, _) -> (("GetProperty(" ^ ((quoted (key))) ^ ")"))
| Bytecode.Get_index (_) -> ("GetIndex")
| Bytecode.Set_property (key, _) -> (("SetProperty(" ^ ((quoted (key))) ^ ")"))
| Bytecode.Set_index (_) -> ("SetIndex")
| Bytecode.Make_closure { code = code; captures = captures; definition = _; _ } -> ((tag_text ("MakeClosure") ((let evaluated_1 = (U64.to_str (code)) in
let evaluated_2 = ("[" ^ ((Rstr.join_with ((Rlist.map (captures) ((fun capture ->
(U64.to_str (capture)))))) (", "))) ^ "]") in
(Rlist.of_list [ evaluated_1; evaluated_2 ])))))
| Bytecode.Call (site) -> ((let evaluated_1 = ((U64.to_str ((site : Bytecode.call_site).count))) in
let evaluated_2 = ((quoted ((site : Bytecode.call_site).written))) in
("Call(" ^ evaluated_1 ^ ", " ^ evaluated_2 ^ ")")))
| Bytecode.Call_spread { written = written; at = _; _ } -> (("CallSpread(" ^ ((quoted (written))) ^ ")"))
| Bytecode.Method_lookup (name, _) -> (("MethodLookup(" ^ ((quoted (name))) ^ ")"))
| Bytecode.Call_method { name = name; site = site; _ } -> ((let evaluated_1 = ((quoted (name))) in
let evaluated_2 = ((U64.to_str ((site : Bytecode.call_site).count))) in
("CallMethod(" ^ evaluated_1 ^ ", " ^ evaluated_2 ^ ")")))
| Bytecode.Call_indexed (site) -> (("CallIndexed(" ^ ((U64.to_str ((site : Bytecode.call_site).count))) ^ ")"))
| Bytecode.Call_method_spread { name = name; written = _; at = _; _ } -> (("CallMethodSpread(" ^ ((quoted (name))) ^ ")"))
| Bytecode.Construct { count = count; callee = _; at = _; _ } -> (("Construct(" ^ ((U64.to_str (count))) ^ ")"))
| Bytecode.Iter_start (_) -> ("IterStart")
| Bytecode.Iter_next { slot = slot; exit = exit; _ } -> ((let evaluated_1 = ((U64.to_str (slot))) in
let evaluated_2 = ((U64.to_str (exit))) in
("IterNext(" ^ evaluated_1 ^ ", " ^ evaluated_2 ^ ")")))
| Bytecode.Destructure_items (_) -> ("DestructureItems")
| Bytecode.Item_of (place) -> (("ItemOf(" ^ ((U64.to_str (place))) ^ ")"))
| Bytecode.Items_from (place) -> (("ItemsFrom(" ^ ((U64.to_str (place))) ^ ")"))
| Bytecode.Check_destructurable { properties = properties; origin = _; at = _; _ } -> ((tag_text ("CheckDestructurable") ((Rlist.of_list [ (quoted_list ((Rlist.map (properties) ((fun p ->
(p : Roc_shaped_ast.property_pattern).property_pattern_key))))) ]))))
| Bytecode.Properties_left { keys = keys; at = _; _ } -> (("PropertiesLeft(" ^ ((quoted_list (keys))) ^ ")"))
| Bytecode.Enter_try { handler = handler; kind = kind; _ } -> (("EnterTry(" ^ ((U64.to_str (handler))) ^ ", " ^ ((handling_text (kind))) ^ ")"))
| Bytecode.Leave_try -> ("LeaveTry")
| Bytecode.Rethrow -> ("Rethrow")
| Bytecode.Return -> ("Return")
| Bytecode.Throw (_) -> ("Throw")
| Bytecode.Finish -> ("Finish"))

let program_text (program : Bytecode.program) : Rstr.t =
begin
let out = ref ("") in
let index = ref (0) in
Rlist.iter ((program : Bytecode.program).codes) (fun code ->
begin
let name = (if (U64.is_eq (!index) ((program : Bytecode.program).main)) then (begin
("code " ^ ((U64.to_str (!index))) ^ " (main)")
end)
else (begin
("code " ^ ((U64.to_str (!index))))
end)) in
let parts = (let evaluated_1 = ("frame " ^ ((U64.to_str ((code : Bytecode.code).frame_size)))) in
let evaluated_2 = ("arguments " ^ ((arguments_text ((code : Bytecode.code).arguments)))) in
let evaluated_3 = ("entry [" ^ ((Rstr.join_with ((Rlist.map ((code : Bytecode.code).entry) (entry_step_text))) (", "))) ^ "]") in
(Rlist.of_list [ evaluated_1; evaluated_2; evaluated_3 ])) in
out := (Rstr.concat (!out) (((name) ^ ": " ^ ((Rstr.join_with (parts) (", "))) ^ "\n")));
let place = ref (0) in
Rlist.iter ((code : Bytecode.code).ops) (fun instruction ->
begin
out := (Rstr.concat (!out) ((let evaluated_1 = ((U64.to_str (!place))) in
let evaluated_2 = ((instruction_text (instruction))) in
(evaluated_1 ^ "  " ^ evaluated_2 ^ "\n"))));
place := ((!place) + (1));
()
end);
index := ((!index) + (1));
()
end);
!out
end

let dump_of (src : Rstr.t) (library : Roc_shaped_ast.library) : (Rstr.t, Rstr.t) result =
(match (Front_end.resolved_program (src) ((Roc_shaped.hand_library library))) with
| Ok (resolved) -> ((match (Compile.program (resolved.tree)) with
| Ok (program) -> (Ok ((program_text (program))))
| Error (Compile.Unsupported (why)) -> (Error (("js: " ^ (why) ^ "\n")))))
| Error (fault) -> (begin
let place = (let evaluated_1 = ((U64.to_str ((fault : Lexer.fault).position.line))) in
let evaluated_2 = ((U64.to_str ((fault : Lexer.fault).position.column))) in
("line " ^ evaluated_1 ^ ", column " ^ evaluated_2)) in
Error (("js: " ^ ((fault : Lexer.fault).why) ^ " (" ^ (place) ^ ")\n"))
end))
