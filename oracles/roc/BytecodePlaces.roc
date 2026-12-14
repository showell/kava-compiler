# The places the compiler's bytecode carries, which the `.dump` format leaves
# out (BytecodeLines.roc prints no `at`): each code's form, its
# declarations' places, and the place of every instruction that carries one,
# then the program's frame. The backends join their facts to the bytecode by
# these places, so the VM's cutover holds them (docs/VM.md):
#
#   code <n>[ (main)]: form <Ordinary|MakesInstances|Method>
#   declaration <slot> <line>:<column>
#   <pc>  <Tag> <line>:<column>
#   frame Slot <n> | frame Boxed <n> | frame none
#
# Each instruction's OWN place is printed (`MakeClosure`'s is its
# function's), and an instruction without one is left out. Places nested in
# an instruction's payload are NOT printed: Construct's callee, IterStart's
# and AppendSpread's source, the `Written(expression)` origins
# (DestructureItems, CheckDestructurable) and CheckDestructurable's property
# patterns; those trees' places are unheld here. Run by BytecodeDump.roc's `places` mode; the port's own
# printer (checks/bytecode_places.ml) is written by hand, and
# checks/compare_places.ml holds it to the `.places` and `.canvas-places`
# oracles this writes (scripts/refresh_vm_oracles.shale).
import js.Ast
import js.Bytecode
import js.Compile
import js.Parser

BytecodePlaces :: [].{
	## The program's places, or, as `Err`, the line `js: <why>` that the
	## parser's or the compiler's refusal prints, as BytecodeLines.dump_of.
	places_of : Str, Ast.Library -> Try(Str, Str)
	places_of = |src, library|
		match Parser.program_of(src, library) {
			Ok(tree) => match Compile.program(tree) {
				Ok(program) => Ok(BytecodePlaces.program_text(program))
				Err(Unsupported(why)) => Err("js: ${why}\n")
			}
			Err(fault) => {
				place = "line ${fault.line.to_str()}, column ${fault.column.to_str()}"
				Err("js: ${fault.why} (${place})\n")
			}
		}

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
			$out = Str.concat($out, "${name}: form ${BytecodePlaces.form_text(code.form)}\n")
			for declaration in code.declarations {
				$out = Str.concat($out, "declaration ${declaration.slot.to_str()} ${BytecodePlaces.where_text(declaration.at)}\n")
			}
			var $pc = 0.U64
			for instruction in code.ops {
				place = BytecodePlaces.instruction_place(instruction)
				if place != "" {
					$out = Str.concat($out, "${$pc.to_str()}  ${place}\n")
				}
				$pc = $pc + 1
			}
			$index = $index + 1
		}
		frame = match program.frame {
			Declared(Slot(slot)) => "frame Slot ${slot.to_str()}"
			Declared(Boxed(slot)) => "frame Boxed ${slot.to_str()}"
			Undeclared => "frame none"
		}
		Str.concat($out, "${frame}\n")
	}

	form_text : Ast.Form -> Str
	form_text = |form|
		match form {
			Ordinary => "Ordinary"
			MakesInstances => "MakesInstances"
			Method => "Method"
		}

	where_text : Ast.Where -> Str
	where_text = |at| "${at.line.to_str()}:${at.column.to_str()}"

	placed : Str, Ast.Where -> Str
	placed = |tag, at| "${tag} ${BytecodePlaces.where_text(at)}"

	## An instruction's tag and place, or "" for one that carries none. Every
	## tag is named, so a new instruction is a decision here.
	instruction_place : Bytecode.Op -> Str
	instruction_place = |instruction|
		match instruction {
			PushNumber(_) => ""
			PushText(_) => ""
			PushBoolean(_) => ""
			PushNull => ""
			PushUndefined => ""
			Pop => ""
			Duplicate => ""
			DuplicatePair => ""
			Nip => ""
			Swap => ""
			Rotate => ""
			LoadLocal(_) => ""
			StoreLocal(_) => ""
			SetLocal(_) => ""
			LoadBoxed(named) => BytecodePlaces.placed("LoadBoxed", named.at)
			PeekBoxed(_) => ""
			StoreBoxed(assigned) => BytecodePlaces.placed("StoreBoxed", assigned.at)
			SetBoxed(_) => ""
			NewBox(_) => ""
			CopyBox(_) => ""
			LoadBuiltin(_) => ""
			MissingName({ name: _, at }) => BytecodePlaces.placed("MissingName", at)
			ThrowUnready({ name: _, at }) => BytecodePlaces.placed("ThrowUnready", at)
			ThrowConstant(at) => BytecodePlaces.placed("ThrowConstant", at)
			Refuse(_) => ""
			AppendLocal({ slot: _, at }) => BytecodePlaces.placed("AppendLocal", at)
			UpdateLocal({ slot: _, step }) => BytecodePlaces.placed("UpdateLocal", step.at)
			UpdateBoxed({ slot: _, name: _, kind: _, step }) => BytecodePlaces.placed("UpdateBoxed", step.at)
			UpdateFixed(at) => BytecodePlaces.placed("UpdateFixed", at)
			UpdateProperty({ key: _, step }) => BytecodePlaces.placed("UpdateProperty", step.at)
			UpdateIndex(step) => BytecodePlaces.placed("UpdateIndex", step.at)
			Unary(_, at) => BytecodePlaces.placed("Unary", at)
			Binary(_, at) => BytecodePlaces.placed("Binary", at)
			TemplatePart(_, at) => BytecodePlaces.placed("TemplatePart", at)
			Jump(_) => ""
			Loop(_) => ""
			JumpIfFalse(_) => ""
			SkipIfFalsy(_) => ""
			SkipIfTruthy(_) => ""
			SkipIfDefined(_) => ""
			SkipIfNotUndefined(_) => ""
			JumpIfSame(_) => ""
			ShortIfNullish(_) => ""
			MakeArray({ count: _, at }) => BytecodePlaces.placed("MakeArray", at)
			NewArray => ""
			AppendItem => ""
			AppendSpread({ source: _, at }) => BytecodePlaces.placed("AppendSpread", at)
			NewObject => ""
			NewInstance(_) => ""
			InstanceOf(_) => ""
			SetField(_) => ""
			SpreadFields(at) => BytecodePlaces.placed("SpreadFields", at)
			GetProperty(_, at) => BytecodePlaces.placed("GetProperty", at)
			GetIndex(at) => BytecodePlaces.placed("GetIndex", at)
			SetProperty(_, at) => BytecodePlaces.placed("SetProperty", at)
			SetIndex(at) => BytecodePlaces.placed("SetIndex", at)
			MakeClosure({ code: _, captures: _, definition }) => BytecodePlaces.placed("MakeClosure", Box.unbox(definition).at)
			Call(site) => BytecodePlaces.placed("Call", site.at)
			CallSpread({ written: _, at }) => BytecodePlaces.placed("CallSpread", at)
			MethodLookup(_, at) => BytecodePlaces.placed("MethodLookup", at)
			CallMethod({ name: _, site }) => BytecodePlaces.placed("CallMethod", site.at)
			CallIndexed(site) => BytecodePlaces.placed("CallIndexed", site.at)
			CallMethodSpread({ name: _, written: _, at }) => BytecodePlaces.placed("CallMethodSpread", at)
			Construct({ count: _, callee: _, at }) => BytecodePlaces.placed("Construct", at)
			IterStart({ source: _, at }) => BytecodePlaces.placed("IterStart", at)
			IterNext(_) => ""
			DestructureItems({ origin: _, at }) => BytecodePlaces.placed("DestructureItems", at)
			ItemOf(_) => ""
			ItemsFrom(_) => ""
			CheckDestructurable({ properties: _, origin: _, at }) => BytecodePlaces.placed("CheckDestructurable", at)
			PropertiesLeft({ keys: _, at }) => BytecodePlaces.placed("PropertiesLeft", at)
			EnterTry(_) => ""
			LeaveTry => ""
			Rethrow => ""
			Return => ""
			Throw(at) => BytecodePlaces.placed("Throw", at)
			Finish => ""
		}
}
