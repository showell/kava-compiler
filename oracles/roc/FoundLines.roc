app [main!] {
	js: "../js/roc/main.roc",
	kava: "../kava/roc/main.roc",
	pf: platform "../native/platform/main.roc",
}

# The `kava-found 1` oracle (docs/MIDDLE.md, section 3, says the format): a
# KavaScript program read by KavaProgram.read's steps up to and including
# the ownership rules' `found_in` (KavaProgram.found_of), and printed as their first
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
# **THE STEPS ARE KavaProgram.found_of's,** the prefix KavaProgram.read
# itself goes on from, so every Found printed is read's own, a program read
# refuses after `found_in` included; this file holds only the format.
import pf.Echo
import kava.KavaOwnership
import kava.KavaProgram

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

## The oracle of the program `text` from `file`, read as kava's modes read
## it (`EnforcedOnly`, so the claims' sizes are held): its header line, then
## its refusal's line or its `Found`'s sections.
oracle_lines : Str, Str -> Str
oracle_lines = |file, text| {
	body = match KavaProgram.found_of({ file, text, additions: EnforcedOnly }) {
		Ok(owned) => found_lines(owned.found)
		Err(refusal) => refusal_line(refusal)
	}
	"kava-found 1\n${body}"
}

## The step's word in the format.
step_word : KavaProgram.Step -> Str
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

refusal_line : KavaProgram.Refusal -> Str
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
