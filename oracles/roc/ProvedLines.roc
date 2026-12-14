app [main!] {
	js: "../js/roc/main.roc",
	kava: "../kava/roc/main.roc",
	pf: platform "../native/platform/main.roc",
}

# The `kava-proved 1` oracle: a KavaScript program read by every step of
# KavaProgram.read (KavaProgram.read_steps), printed as its first refusal,
# named by the step that made it, or as what the type rules proved
# (KavaTypingProved.Proved), so the hand-written typing (U5) is held table
# by table.
#
#   proved-lines <file> "<program>"...
#
# The program may come in several arguments, joined in order with nothing
# between, as kava's command takes it. It prints the oracle and exits 0, a
# refusal included; a refusal whose text holds a tab or a line break, which
# the format can't hold, crashes, and so does a trap whose type is none of
# the format's.
#
# **WHAT IT RUNS.** `read` with `additions: EnforcedOnly`, as every mode of
# kava's command, and `claims: Measured`, which skips the static cost check
# (U6's), so a program that check would refuse still reaches the type
# rules and is printed. So no refusal here is at `cost`.
#
# **THE FORMAT.** The first line is `kava-proved 1`. A refused program then
# has one line, `refused <TAB> <step> <TAB> <line> <TAB> <column> <TAB>
# <why>`: a step of `found_of` (`step_word`, as FoundLines.roc's, so such a
# refusal is the `.found` oracle's line for line), or one after it
# (`read_step_word`). A program read has a `judged <TAB> true|false` line
# (KavaTyping.is_judged: whether the type rules ran), then these sections,
# each `<heading> <TAB> <count>`, then one line per item, numbered from 0:
#
#   traps            trap <TAB> i <TAB> line <TAB> column <TAB> <kind> <TAB> i32|i64|number|-
#   declared-fields  declared-field <TAB> i <TAB> line <TAB> column
#   bindings         binding <TAB> i <TAB> line <TAB> column <TAB> <shape>
#   expressions      expression <TAB> i <TAB> line <TAB> column <TAB> <node> <TAB> <shape>
#   signatures       signature <TAB> i <TAB> line <TAB> column <TAB> "<name>" <TAB> <result> <TAB> [("<p>", <proof>), ...]
#
# Traps print in Proved's order, before `read` drops the traps an `expect`
# states; a trap's last field is its integer type, `-` for the item traps
# (`Indexed`, `Stored`, `Missing`), whose shape no reader reads as a type,
# and `number` for a `Kept` conversion to a number (`toNumber`), whose
# type is the conversion's target.
# Declared fields print in list order. Bindings, expressions and signatures
# are Dicts, so they print sorted by line, column and node word, and no
# Dict's order shows. Values take ReaderLines.roc's grammar: a shape
# structurally (`i32`, `Items(s)`, `Record([("a", s)])`, ...), a Str quoted
# with its bytes escaped, a tag by its Roc name with its payloads as
# `Name(a, b)`, a proof `Proved(<shape>)` or `Unknown`.
#
# **IT IS BUILT FROM A COPY AT roc-js-interpreter's `kava-compiler-oracles/`**
# (scripts/refresh_middle_oracles.shale stages it there, builds it with that
# repository's tools/roc_build.shale and takes it away), so the header's
# paths are relative to that folder. KavaState is not exposed by kava's
# package, so the function over the program read goes unannotated.
import pf.Echo
import kava.KavaProgram
import kava.KavaTypes
import kava.KavaTyping
import kava.KavaTypingProved

main! : List(Str) => Try({}, [Exit(I8)])
main! = |arguments| match arguments.get(0) {
	Ok(file) if arguments.len() > 1 => {
		text = Str.join_with(arguments.drop_first(1), "")
		Echo.write!(oracle_lines(file, text))
		Ok({})
	}
	_ => {
		Echo.write!("usage: proved-lines <file> \"<program>\"...\n")
		Err(Exit(2))
	}
}

## The oracle of the program `text` from `file`: its header line, then its
## refusal's line or what the type rules proved.
oracle_lines : Str, Str -> Str
oracle_lines = |file, text| {
	given = { file, text, claims: Measured, additions: EnforcedOnly }
	body = match KavaProgram.read_steps(given, EdgesUnused) {
		Ok(program) => proved_lines(program)
		Err(refusal) => {
			word = match refusal.step {
				Prefix(step) => step_word(step)
				After(step) => read_step_word(step)
			}
			refusal_line(word, refusal.fault)
		}
	}
	"kava-proved 1\n${body}"
}

## A step of `found_of`'s word in the format: FoundLines.roc's.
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

## A step after `found_of`'s word in the format.
read_step_word : KavaProgram.ReadStep -> Str
read_step_word = |step| match step {
	Handovers => "handovers"
	BlockFunctions => "block-functions"
	EarlyCalls => "early-calls"
	Cost => "cost"
	EnforcedOnly => "enforced-only"
	Typing => "typing"
	Contracts => "contracts"
	Arity => "arity"
	ExpectsCut => "expects-cut"
}

refusal_line : Str, { why : Str, line : U64, column : U64 } -> Str
refusal_line = |step, fault| {
	if fault.why.contains("\t") or fault.why.contains("\n") {
		crash "ProvedLines: a refusal holds a tab or a line break, which the format can't hold: ${fault.why}"
	}
	"refused\t${step}\t${fault.line.to_str()}\t${fault.column.to_str()}\t${fault.why}\n"
}

## The program read: whether it is judged, then each section.
proved_lines = |program| {
	proved = program.typing
	traps = proved.traps.map(
		|trap| "${place(trap.at)}\t${kind_value(trap.kind)}\t${trap_type(trap)}",
	)
	bindings = proved.bindings.to_list().sort_with(|(one, _), (other, _)| place_order(one, other)).map(
		|(at, shape)| "${place(at)}\t${shape_value(shape)}",
	)
	expressions = proved.expressions.to_list().sort_with(|(one, _), (other, _)| site_order(one, other)).map(
		|(site, shape)| "${place(site.at)}\t${node_word(site.node)}\t${shape_value(shape)}",
	)
	signatures = proved.signatures.to_list().sort_with(|(one, _), (other, _)| place_order(one, other)).map(
		|(at, signature)| "${place(at)}\t${signature_value(signature)}",
	)
	Str.join_with(
		[
			"judged\t${bool_value(KavaTyping.is_judged(program.reader))}\n",
			section("traps", "trap", traps),
			section("declared-fields", "declared-field", proved.declared_fields.map(place)),
			section("bindings", "binding", bindings),
			section("expressions", "expression", expressions),
			section("signatures", "signature", signatures),
		],
		"",
	)
}

## A section: its heading and count, then each item numbered.
section : Str, Str, List(Str) -> Str
section = |heading, item, items| {
	numbered = items.map_with_index(|each, index| "${item}\t${index.to_str()}\t${each}\n")
	"${heading}\t${items.len().to_str()}\n${Str.join_with(numbered, "")}"
}

place : { line : U64, column : U64 } -> Str
place = |at| "${at.line.to_str()}\t${at.column.to_str()}"

## Which of two places comes first: by line, then by column.
place_order : { line : U64, column : U64 }, { line : U64, column : U64 } -> [Before, Same, After]
place_order = |one, other|
	if one.line < other.line {
		Before
	} else if one.line > other.line {
		After
	} else if one.column < other.column {
		Before
	} else if one.column > other.column {
		After
	} else {
		Same
	}

## Which of two sites comes first: by place, then by node word.
site_order : KavaTypingProved.Site, KavaTypingProved.Site -> [Before, Same, After]
site_order = |one, other| match place_order(one.at, other.at) {
	Same => words_order(node_word(one.node), node_word(other.node))
	order => order
}

## Which of two words comes first, byte by byte, a word before the longer
## words it starts.
words_order : Str, Str -> [Before, Same, After]
words_order = |one, other| {
	left = one.to_utf8()
	right = other.to_utf8()
	var $at = 0
	while $at < left.len() and $at < right.len() {
		mine = left.get($at) ?? crash "ProvedLines.words_order: inside the word"
		theirs = right.get($at) ?? crash "ProvedLines.words_order: inside the word"
		if mine < theirs {
			return Before
		}
		if mine > theirs {
			return After
		}
		$at = $at + 1
	}
	if left.len() < right.len() {
		Before
	} else if left.len() > right.len() {
		After
	} else {
		Same
	}
}

node_word : [Binary, Unary, Step, Call, Member, Index, ArrayLit, Rest] -> Str
node_word = |node| match node {
	Binary => "Binary"
	Unary => "Unary"
	Step => "Step"
	Call => "Call"
	Member => "Member"
	Index => "Index"
	ArrayLit => "ArrayLit"
	Rest => "Rest"
}

kind_value = |kind| match kind {
	Overflow => "Overflow"
	Remainder => "Remainder"
	Negated => "Negated"
	Compound(operator) => tagged("Compound", [text_value(operator)])
	Stepped(step, fixity) => tagged("Stepped", [step_value(step), fixity_value(fixity)])
	Divided => "Divided"
	Floored => "Floored"
	Converted(shape) => tagged("Converted", [shape_value(shape)])
	Kept => "Kept"
	Wrapped => "Wrapped"
	Absolute => "Absolute"
	Powered => "Powered"
	Indexed => "Indexed"
	Stored => "Stored"
	Missing => "Missing"
}

## A trap's integer type: `-` for an item trap, whose `scalar` holds the
## item's shape, and an integer operation's `i32` or `i64`, or a `Kept`
## conversion's target, `number` for `toNumber`.
trap_type : KavaTypingProved.Trap -> Str
trap_type = |trap| match trap.kind {
	Indexed | Stored | Missing => "-"
	_ =>
		match trap.scalar {
			Whole32 => "i32"
			Whole64 => "i64"
			Number if trap.kind == Kept => "number"
			other => crash "ProvedLines: a trap at ${place(trap.at)} whose type is none of the format's: ${shape_value(other)}"
		}
}

step_value = |step| match step {
	Increment => "Increment"
	Decrement => "Decrement"
}

fixity_value = |fixity| match fixity {
	Prefix => "Prefix"
	Postfix => "Postfix"
}

signature_value : KavaTypingProved.Signature -> Str
signature_value = |signature| {
	parameters = signature.parameters.map(
		|parameter| tuple([text_value(parameter.name), proof_value(parameter.proof)]),
	)
	"${text_value(signature.name)}\t${proof_value(signature.result)}\t${list_value(parameters)}"
}

proof_value : KavaTypingProved.Proof -> Str
proof_value = |proof| match proof {
	Proved(shape) => tagged("Proved", [shape_value(shape)])
	Unknown => "Unknown"
}

# ---- the grammar's forms: ReaderLines.roc's ---------------------------------

list_value : List(Str) -> Str
list_value = |items| "[${Str.join_with(items, ", ")}]"

tuple : List(Str) -> Str
tuple = |items| "(${Str.join_with(items, ", ")})"

tagged : Str, List(Str) -> Str
tagged = |name, payloads| "${name}(${Str.join_with(payloads, ", ")})"

bool_value : Bool -> Str
bool_value = |bool| if bool "true" else "false"

## A Str in quotes, its bytes escaped.
text_value : Str -> Str
text_value = |text| {
	var $out = ['"']
	for byte in text.to_utf8() {
		$out = List.concat($out, byte_escaped(byte))
	}
	$out = $out.append('"')
	Str.from_utf8($out) ?? crash "ProvedLines.text_value: the escapes keep a Str's characters whole"
}

byte_escaped : U8 -> List(U8)
byte_escaped = |byte|
	if byte == '\\' {
		['\\', '\\']
	} else if byte == '"' {
		['\\', '"']
	} else if byte == '\n' {
		['\\', 'n']
	} else if byte == '\t' {
		['\\', 't']
	} else if byte == '\r' {
		['\\', 'r']
	} else if byte < 0x20 or byte == 0x7f {
		['\\', 'x', hex_digit(byte // 16), hex_digit(byte % 16)]
	} else {
		[byte]
	}

hex_digit : U8 -> U8
hex_digit = |value| if value < 10 '0' + value else 'A' + value - 10

shape_value : KavaTypes.Shape -> Str
shape_value = |shape| match shape {
	Number => "number"
	Whole32 => "i32"
	Whole64 => "i64"
	Text => "string"
	Boolean => "boolean"
	Big => "bigint"
	Items(item) => tagged("Items", [shape_value(item)])
	Record(fields) => tagged("Record", [list_value(fields.map(|(name, field)| tuple([text_value(name), shape_value(field)])))])
	Instance(class_name) => tagged("Instance", [text_value(class_name)])
	Keyed(key, value) => tagged("Keyed", [shape_value(key), shape_value(value)])
	Members(item) => tagged("Members", [shape_value(item)])
}
