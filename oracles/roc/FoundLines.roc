app [main!] {
	js: "../js/roc/main.roc",
	kava: "../kava/roc/main.roc",
	pf: platform "../native/platform/main.roc",
}

# The `kava-found 1` oracle (docs/MIDDLE.md, section 3, says the format): a
# KavaScript program read by KavaProgram.read's steps up to and including
# the ownership rules' `found_in`, in its order, and printed as their first
# refusal, named by the step that made it, or as the `Found` they give.
#
#   found-lines <file> "<program>"...
#
# The program may come in several arguments, joined in order with nothing
# between, as kava's command takes it (Kava.roc's header, `SPLIT`). It
# prints the oracle and exits 0, a refusal included; a refusal whose text
# holds a tab or a line break, which the format can't hold, crashes.
#
# **IT IS BUILT FROM A COPY AT roc-js-interpreter's `kava-compiler-oracles/`**
# (scripts/refresh_middle_oracles.shale stages it there, builds it with that
# repository's tools/roc_build.shale and takes it away), so the header's
# paths are relative to that folder.
#
# **THE STEPS ARE KavaProgram.read's, WRITTEN AGAIN HERE,** so each run
# also calls KavaProgram.read itself and crashes unless the two agree
# (`checked_against_read`): a program read accepts has this Found, exactly
# read's `found`; a program the steps refuse is refused by read with the
# same fault. A program read refuses after `found_in` is the one case it
# can't check: its Found is the steps' alone. The lasting cure is one
# prefix function in kava that read itself calls (docs/MIDDLE.md, section
# 3).
import pf.Echo
import js.Lexer
import kava.KavaBindings
import kava.KavaOwnership
import kava.KavaOwnershipExpects
import kava.KavaProgram
import kava.KavaReader
import kava.KavaRules
import kava.KavaTokens

## A step of KavaProgram.read up to `found_in`, in its order.
Step : [
	Tokens,
	Reader,
	Claims,
	Ghosts,
	Tree,
	Expects,
	Defaults,
	Math,
	Searches,
	Builtins,
	Found,
]

## The first refusal, and the step that made it.
Refusal : { step : Step, fault : Lexer.Fault }

main! : List(Str) => Try({}, [Exit(I8)])
main! = |arguments| match arguments.get(0) {
	Ok(file) if arguments.len() > 1 => {
		text = Str.join_with(arguments.drop_first(1), "")
		Echo.write!(oracle_lines(file, text))
		Ok({})
	}
	_ => {
		Echo.write!("usage: found-lines <file> \"<program>\"...\n")
		Err(Exit(2))
	}
}

## The oracle of the program `text` from `file`: its header line, then its
## refusal's line or its `Found`'s sections.
oracle_lines : Str, Str -> Str
oracle_lines = |file, text| {
	body = match checked_against_read(file, text, found_of(file, text)) {
		Ok(found) => found_lines(found)
		Err(refusal) => refusal_line(refusal)
	}
	"kava-found 1\n${body}"
}

## What the ownership rules found, or the first refusal of the steps up to
## them, read as kava's modes read the program (`EnforcedOnly`, so the
## claims' sizes are held).
found_of : Str, Str -> Try(KavaOwnership.Found, Refusal)
found_of = |file, text| {
	src = text.to_utf8()
	tokens = at_step(KavaTokens.spanned_tokens_of(src), Tokens)?
	reader = at_step(KavaReader.program({ src, tokens, file, contracts: Proved }), Reader)?
	at_step(KavaRules.claims_measured(reader), Claims)?
	at_step(KavaRules.ghosts_kept_apart(reader), Ghosts)?
	tree = at_step(KavaOwnership.tree_of(reader, ExpectsAsCode), Tree)?
	at_step(KavaOwnershipExpects.expects_read_only(reader), Expects)?
	bindings = KavaBindings.of(tree)
	at_step(KavaRules.defaults_held(bindings), Defaults)?
	at_step(KavaRules.math_held(bindings), Math)?
	at_step(KavaRules.searches_held(bindings), Searches)?
	at_step(KavaRules.builtins_kept(bindings), Builtins)?
	at_step(KavaOwnership.found_in(reader, tree), Found)
}

## The steps' answer, once KavaProgram.read, as kava's strip and checked
## modes call it, agrees with it; a disagreement crashes, since the steps
## would no longer be kava's.
checked_against_read : Str, Str, Try(KavaOwnership.Found, Refusal) -> Try(KavaOwnership.Found, Refusal)
checked_against_read = |file, text, stepped| {
	read = KavaProgram.read({ file, text, claims: Checked, additions: EnforcedOnly })
	match (stepped, read) {
		(Ok(found), Ok(program)) => {
			if found != program.found {
				crash "FoundLines: ${file}: the steps' Found is not KavaProgram.read's"
			}
			stepped
		}
		(Ok(_), Err(_)) => stepped
		(Err(refusal), Ok(_)) => {
			crash "FoundLines: ${file}: the steps refuse at ${step_word(refusal.step)}, but KavaProgram.read accepts it"
		}
		(Err(refusal), Err(fault)) => {
			if refusal.fault != fault {
				crash "FoundLines: ${file}: the steps refuse at ${step_word(refusal.step)} with another fault than KavaProgram.read's: ${refusal.fault.why} / ${fault.why}"
			}
			stepped
		}
	}
}

## A step's answer, its fault named by the step.
at_step : Try(a, Lexer.Fault), Step -> Try(a, Refusal)
at_step = |answer, step| match answer {
	Ok(value) => Ok(value)
	Err(fault) => Err({ step, fault })
}

## The step's word in the format.
step_word : Step -> Str
step_word = |step| match step {
	Tokens => "tokens"
	Reader => "reader"
	Claims => "claims"
	Ghosts => "ghosts"
	Tree => "tree"
	Expects => "expects"
	Defaults => "defaults"
	Math => "math"
	Searches => "searches"
	Builtins => "builtins"
	Found => "found"
}

refusal_line : Refusal -> Str
refusal_line = |{ step, fault }| {
	if fault.why.contains("\t") or fault.why.contains("\n") {
		crash "FoundLines: a refusal holds a tab or a line break, which the format can't hold: ${fault.why}"
	}
	line = fault.line.to_str()
	column = fault.column.to_str()
	"refused\t${step_word(step)}\t${line}\t${column}\t${fault.why}\n"
}

found_lines : KavaOwnership.Found -> Str
found_lines = |found| {
	appends = found.appends.map_with_index(
		|append, index| {
			name = "${append.name.line.to_str()}\t${append.name.column.to_str()}"
			operator = "${append.operator.line.to_str()}\t${append.operator.column.to_str()}"
			form = match append.form {
				Plus => "Plus"
				PlusAssign => "PlusAssign"
			}
			"append\t${index.to_str()}\t${name}\t${operator}\t${form}\n"
		},
	)
	Str.join_with(
		[
			section_lines({ heading: "moves", item: "move", places: found.moves }),
			"appends\t${found.appends.len().to_str()}\n",
			Str.join_with(appends, ""),
			section_lines({ heading: "takes", item: "take", places: found.takes }),
			section_lines({ heading: "take-calls", item: "take-call", places: found.take_calls }),
		],
		"",
	)
}

## A section of places: its heading and count, then each place numbered.
section_lines : { heading : Str, item : Str, places : List({ line : U64, column : U64 }) } -> Str
section_lines = |{ heading, item, places }| {
	numbered = places.map_with_index(
		|place, index| "${item}\t${index.to_str()}\t${place.line.to_str()}\t${place.column.to_str()}\n",
	)
	"${heading}\t${places.len().to_str()}\n${Str.join_with(numbered, "")}"
}
