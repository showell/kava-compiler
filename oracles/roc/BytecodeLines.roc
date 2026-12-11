# js-dump's bytecode lines (js/roc/JsDump.roc says the format) as a module,
# so the transpiler writes them with the compiler it prints (docs/VM.md,
# lane 2): the port's bytecode is printed by this module's OCaml, and the
# app BytecodeDump.roc runs this Roc, which must print each console input's
# `.dump` byte for byte (scripts/refresh_vm_oracles.shale checks it). The
# printing is JsDump.roc's, but for `Str.inspect`, which the transpiler has
# no rule for: each payload's text is written out (`quoted`, the tags'
# names), as Roc's dev build's inspect writes them: a Str in quotes, its `\`
# and `"` escaped; an F64 as `to_str`; a Bool `True` or `False`; a list
# `[a, b]`; a tag its name.
#
# Read by the transpiler and by roc-types from a scratch copy whose header
# paths reach the checkout `source=` names (scripts/transpile.shale).
import js.Ast
import js.Bytecode
import js.Compile
import js.Parser

BytecodeLines :: [].{
	## js-dump's output for the program `src` read on `library`: its
	## bytecode, or, as `Err`, the line `js: <why>` that the parser's or
	## the compiler's refusal prints (js-dump then exits 1).
	dump_of : Str, Ast.Library -> Try(Str, Str)
	dump_of = |src, library|
		match Parser.program_of(src, library) {
			Ok(tree) => match Compile.program(tree) {
				Ok(program) => Ok(BytecodeLines.program_text(program))
				Err(Unsupported(why)) => Err("js: ${why}\n")
			}
			Err(fault) => {
				place = "line ${fault.line.to_str()}, column ${fault.column.to_str()}"
				Err("js: ${fault.why} (${place})\n")
			}
		}

	## Every function's code, in the order of `program.codes`.
	program_text : Bytecode.Program -> Str
	program_text = |program| {
		var $out = ""
		var $index = 0
		for code in program.codes {
			name = if $index == program.main {
				"code ${$index.to_str()} (main)"
			} else {
				"code ${$index.to_str()}"
			}
			parts = [
				"frame ${code.frame_size.to_str()}",
				"arguments ${BytecodeLines.arguments_text(code.arguments)}",
				"entry [${Str.join_with(code.entry.map(BytecodeLines.entry_step_text), ", ")}]",
			]
			$out = Str.concat($out, "${name}: ${Str.join_with(parts, ", ")}\n")
			var $place = 0.U64
			for instruction in code.ops {
				$out = Str.concat($out, "${$place.to_str()}  ${BytecodeLines.instruction_text(instruction)}\n")
				$place = $place + 1
			}
			$index = $index + 1
		}
		$out
	}

	## How a call's arguments reach the frame, as the code line writes it.
	arguments_text : Bytecode.Arguments -> Str
	arguments_text = |arguments|
		match arguments {
			Each(count) => "Each(${count.to_str()})"
			Packed(slot) => "Packed(${slot.to_str()})"
		}

	entry_step_text : Bytecode.Entry -> Str
	entry_step_text = |step|
		match step {
			FreshBox(slot) => "FreshBox(${slot.to_str()})"
			FilledBox(slot) => "FilledBox(${slot.to_str()})"
			CapturedBox({ slot, capture }) => "CapturedBox(${slot.to_str()}, ${capture.to_str()})"
		}

	## A Str as Roc's inspect writes it: in quotes, `\` and `"` escaped.
	quoted : Str -> Str
	quoted = |text| {
		backslashes = Str.join_with(text.split_on("\\"), "\\\\")
		"\"${Str.join_with(backslashes.split_on("\""), "\\\"")}\""
	}

	## A list of Strs as Roc's inspect writes it: `["a", "b"]`.
	quoted_list : List(Str) -> Str
	quoted_list = |texts| "[${Str.join_with(texts.map(BytecodeLines.quoted), ", ")}]"

	boolean_text : Bool -> Str
	boolean_text = |value| if value { "True" } else { "False" }

	unary_text : Ast.UnaryOperator -> Str
	unary_text = |operator|
		match operator {
			Not => "Not"
			Negate => "Negate"
			Plus => "Plus"
			TypeOf => "TypeOf"
			BitNot => "BitNot"
		}

	binary_text : Ast.BinaryOperator -> Str
	binary_text = |operator|
		match operator {
			Add => "Add"
			Subtract => "Subtract"
			Multiply => "Multiply"
			Divide => "Divide"
			Remainder => "Remainder"
			Power => "Power"
			StrictEqual => "StrictEqual"
			StrictNotEqual => "StrictNotEqual"
			Less => "Less"
			LessOrEqual => "LessOrEqual"
			Greater => "Greater"
			GreaterOrEqual => "GreaterOrEqual"
			BitAnd => "BitAnd"
			BitOr => "BitOr"
			BitExclusiveOr => "BitExclusiveOr"
			ShiftLeft => "ShiftLeft"
			ShiftRight => "ShiftRight"
			ShiftRightUnsigned => "ShiftRightUnsigned"
		}

	## One instruction as its tag and payload, without its places in the source.
	instruction_text : Bytecode.Op -> Str
	instruction_text = |instruction|
		match instruction {
			PushNumber(number) => "PushNumber(${number.to_str()})"
			PushText(text) => "PushText(${BytecodeLines.quoted(text)})"
			PushBoolean(value) => "PushBoolean(${BytecodeLines.boolean_text(value)})"
			PushNull => "PushNull"
			PushUndefined => "PushUndefined"
			Pop => "Pop"
			Duplicate => "Duplicate"
			DuplicatePair => "DuplicatePair"
			Nip => "Nip"
			Swap => "Swap"
			Rotate => "Rotate"
			LoadLocal(slot) => "LoadLocal(${slot.to_str()})"
			StoreLocal(slot) => "StoreLocal(${slot.to_str()})"
			SetLocal(slot) => "SetLocal(${slot.to_str()})"
			LoadBoxed(named) => "LoadBoxed(${named.slot.to_str()}, ${BytecodeLines.quoted(named.name)})"
			PeekBoxed(slot) => "PeekBoxed(${slot.to_str()})"
			StoreBoxed(assigned) => BytecodeLines.tag_text(
				"StoreBoxed",
				[assigned.slot.to_str(), BytecodeLines.quoted(assigned.name), BytecodeLines.kind_text(assigned.kind)],
			)
			SetBoxed(slot) => "SetBoxed(${slot.to_str()})"
			NewBox(slot) => "NewBox(${slot.to_str()})"
			CopyBox(slot) => "CopyBox(${slot.to_str()})"
			LoadBuiltin(place) => "LoadBuiltin(${place.to_str()})"
			MissingName({ name, at: _ }) => "MissingName(${BytecodeLines.quoted(name)})"
			ThrowUnready({ name, at: _ }) => "ThrowUnready(${BytecodeLines.quoted(name)})"
			ThrowConstant(_) => "ThrowConstant"
			Refuse(why) => "Refuse(${BytecodeLines.quoted(why)})"
			AppendLocal({ slot, at: _ }) => "AppendLocal(${slot.to_str()})"
			UpdateLocal({ slot, step }) => "UpdateLocal(${slot.to_str()}, ${BytecodeLines.update_text(step)})"
			UpdateBoxed({ slot, name, kind, step }) => BytecodeLines.tag_text(
				"UpdateBoxed",
				[
					slot.to_str(),
					BytecodeLines.quoted(name),
					BytecodeLines.kind_text(kind),
					BytecodeLines.update_text(step),
				],
			)
			UpdateFixed(_) => "UpdateFixed"
			UpdateProperty({ key, step }) => "UpdateProperty(${BytecodeLines.quoted(key)}, ${BytecodeLines.update_text(step)})"
			UpdateIndex(step) => "UpdateIndex(${BytecodeLines.update_text(step)})"
			Unary(operator, _) => "Unary(${BytecodeLines.unary_text(operator)})"
			Binary(operator, _) => "Binary(${BytecodeLines.binary_text(operator)})"
			TemplatePart(text, _) => "TemplatePart(${BytecodeLines.quoted(text)})"
			Jump(count) => "Jump(${count.to_str()})"
			Loop(count) => "Loop(${count.to_str()})"
			JumpIfFalse(count) => "JumpIfFalse(${count.to_str()})"
			SkipIfFalsy(count) => "SkipIfFalsy(${count.to_str()})"
			SkipIfTruthy(count) => "SkipIfTruthy(${count.to_str()})"
			SkipIfDefined(count) => "SkipIfDefined(${count.to_str()})"
			SkipIfNotUndefined(count) => "SkipIfNotUndefined(${count.to_str()})"
			JumpIfSame(count) => "JumpIfSame(${count.to_str()})"
			ShortIfNullish(count) => "ShortIfNullish(${count.to_str()})"
			MakeArray({ count, at: _ }) => "MakeArray(${count.to_str()})"
			NewArray => "NewArray"
			AppendItem => "AppendItem"
			AppendSpread(_) => "AppendSpread"
			NewObject => "NewObject"
			NewInstance(names) => "NewInstance(${BytecodeLines.quoted_list(names)})"
			InstanceOf(name) => "InstanceOf(${BytecodeLines.quoted(name)})"
			SetField(key) => "SetField(${BytecodeLines.quoted(key)})"
			SpreadFields(_) => "SpreadFields"
			GetProperty(key, _) => "GetProperty(${BytecodeLines.quoted(key)})"
			GetIndex(_) => "GetIndex"
			SetProperty(key, _) => "SetProperty(${BytecodeLines.quoted(key)})"
			SetIndex(_) => "SetIndex"
			MakeClosure({ code, captures, definition: _ }) => BytecodeLines.tag_text(
				"MakeClosure",
				[code.to_str(), "[${Str.join_with(captures.map(|capture| capture.to_str()), ", ")}]"],
			)
			Call(site) => "Call(${site.count.to_str()}, ${BytecodeLines.quoted(site.written)})"
			CallSpread({ written, at: _ }) => "CallSpread(${BytecodeLines.quoted(written)})"
			MethodLookup(name, _) => "MethodLookup(${BytecodeLines.quoted(name)})"
			CallMethod({ name, site }) => "CallMethod(${BytecodeLines.quoted(name)}, ${site.count.to_str()})"
			CallIndexed(site) => "CallIndexed(${site.count.to_str()})"
			CallMethodSpread({ name, written: _, at: _ }) => "CallMethodSpread(${BytecodeLines.quoted(name)})"
			Construct({ count, callee: _, at: _ }) => "Construct(${count.to_str()})"
			IterStart(_) => "IterStart"
			IterNext({ slot, exit }) => "IterNext(${slot.to_str()}, ${exit.to_str()})"
			DestructureItems(_) => "DestructureItems"
			ItemOf(place) => "ItemOf(${place.to_str()})"
			ItemsFrom(place) => "ItemsFrom(${place.to_str()})"
			CheckDestructurable({ properties, origin: _, at: _ }) => BytecodeLines.tag_text(
				"CheckDestructurable",
				[BytecodeLines.quoted_list(properties.map(|p| p.key))],
			)
			PropertiesLeft({ keys, at: _ }) => "PropertiesLeft(${BytecodeLines.quoted_list(keys)})"
			EnterTry({ handler, kind }) => "EnterTry(${handler.to_str()}, ${BytecodeLines.handling_text(kind)})"
			LeaveTry => "LeaveTry"
			Rethrow => "Rethrow"
			Return => "Return"
			Throw(_) => "Throw"
			Finish => "Finish"
		}

	## A tag and its payload's parts, as Roc writes a tag: `Name(a, b)`.
	tag_text : Str, List(Str) -> Str
	tag_text = |name, parts| "${name}(${Str.join_with(parts, ", ")})"

	kind_text : Bytecode.Kind -> Str
	kind_text = |kind|
		match kind {
			Mutable => "Mutable"
			Fixed => "Fixed"
			SelfName => "SelfName"
		}

	## What a `try`'s handler is for, as `EnterTry`'s line writes it.
	handling_text : Bytecode.Handling -> Str
	handling_text = |handling|
		match handling {
			Catching => "Catching"
			Finishing => "Finishing"
		}

	update_text : Bytecode.Update -> Str
	update_text = |{ delta, fixity, at: _ }| {
		fixity_text = match fixity {
			Prefix => "Prefix"
			Postfix => "Postfix"
		}
		"${delta.to_str()}, ${fixity_text}"
	}
}
