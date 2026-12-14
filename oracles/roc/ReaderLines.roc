app [main!] {
	js: "../js/roc/main.roc",
	kava: "../kava/roc/main.roc",
	pf: platform "../native/platform/main.roc",
}

# The `kava-reader 1` oracle: a KavaScript program's tokens and the reader's
# state (KavaState.State, KavaState.roc), as KavaProgram.found_of makes
# them, printed whole, so the hand reader is held field by field.
#
#   reader-lines <file> "<program>"...
#
# The program may come in several arguments, joined in order with nothing
# between, as kava's command takes it. It prints the oracle and exits 0, a
# refusal included; a refusal whose text holds a tab or a line break, which
# the format can't hold, crashes.
#
# **THE FORMAT.** The first line is `kava-reader 1`. A refused program then
# has one line, `refused <TAB> tokens|reader <TAB> <line> <TAB> <column>
# <TAB> <why>`. A read program has one section per printed field, in
# State's field order: `<field> <TAB> <count>`, then one line per item,
# `<field> <TAB> <i> <TAB> <value>`, numbered from 0 in list order, never
# sorted, since the order is semantic. A scalar field (`file`, `contracts`)
# is one line, `<field> <TAB> <value>`. One grammar prints every value:
#
# - an integer in decimal; a Bool as `true` or `false`;
# - a Str as `"`, its bytes escaped, `"`: `\\`, `\"`, `\n`, `\t`, `\r`, any
#   other byte below 0x20 or equal to 0x7f as `\xHH` (upper-case hex), every
#   other byte as it is;
# - a tag as its Roc name, with its payloads as `Name(a, b)`;
# - a record as `{field=value, ...}`, its fields in the Roc's declared order;
#   a list as `[a, b]`, in list order; a tuple as `(a, b)`;
# - a KavaTypes.Shape structurally, in stored order, never by its spelling
#   (which sorts a record's fields): `number`, `i32`, `i64`, `string`,
#   `boolean`, `bigint`, `Items(s)`, `Record([("a", s), ...])`,
#   `Instance("C")`, `Keyed(k, v)`, `Members(s)`.
#
# Not printed: `carried`, and the reader's working fields (`src`, `tokens`,
# `at`, `code`, `frames`, `olds`, `aliases`, `alias_starts` and
# `results_named`, the uses named `result`, kept apart for the reader alone).
#
# **THE STEPS ARE KavaProgram.found_of's FIRST TWO,** written again here
# since found_of gives no reader state for a program a later step refuses:
# the tokens, then the reader in `Proved` mode (found_of's for
# `EnforcedOnly`, every mode of kava's command). A refusal here is the
# `.found` oracle's `tokens` or `reader` refusal, which the gate holds.
#
# **IT IS BUILT FROM A COPY AT roc-js-interpreter's `kava-compiler-oracles/`**
# (scripts/refresh_middle_oracles.shale stages it there, builds it with that
# repository's tools/roc_build.shale and takes it away), so the header's
# paths are relative to that folder. KavaState is not exposed by kava's
# package, so the functions over its records go unannotated.
import pf.Echo
import kava.KavaReader
import kava.KavaTokens
import kava.KavaTypes

main! : List(Str) => Try({}, [Exit(I8)])
main! = |arguments| match arguments.get(0) {
	Ok(file) if arguments.len() > 1 => {
		text = Str.join_with(arguments.drop_first(1), "")
		Echo.write!(oracle_lines(file, text))
		Ok({})
	}
	_ => {
		Echo.write!("usage: reader-lines <file> \"<program>\"...\n")
		Err(Exit(2))
	}
}

## The oracle of the program `text` from `file`: its header line, then its
## refusal's line or the reader's state.
oracle_lines : Str, Str -> Str
oracle_lines = |file, text| {
	src = text.to_utf8()
	body = match KavaTokens.spanned_tokens_of(src) {
		Err(fault) => refusal_line("tokens", fault)
		Ok(tokens) =>
			match KavaReader.program({ src, tokens, file, contracts: Proved }) {
				Err(fault) => refusal_line("reader", fault)
				Ok(reader) => state_lines(reader)
			}
	}
	"kava-reader 1\n${body}"
}

refusal_line : Str, { why : Str, line : U64, column : U64 } -> Str
refusal_line = |step, fault| {
	if fault.why.contains("\t") or fault.why.contains("\n") {
		crash "ReaderLines: a refusal holds a tab or a line break, which the format can't hold: ${fault.why}"
	}
	"refused\t${step}\t${fault.line.to_str()}\t${fault.column.to_str()}\t${fault.why}\n"
}

## Every printed field of the reader's state, in State's order.
state_lines = |reader|
	Str.join_with(
		[
			"file\t${text_value(reader.file)}\n",
			section("strip_edits", reader.strip_edits.map(edit_value)),
			section("checked_edits", reader.checked_edits.map(edit_value)),
			section(
				"body_wraps",
				reader.body_wraps.map(
					|wrap| record([("opened", edit_value(wrap.opened)), ("ended", edit_value(wrap.ended))]),
				),
			),
			section("uses", reader.uses.map(use_value)),
			section("constants", reader.constants.map(U64.to_str)),
			section("ghost_names", reader.ghost_names.map(text_value)),
			section("ghost_fields", reader.ghost_fields.map(text_value)),
			section("loops", reader.loops.map(stretch_value)),
			section("bodies", reader.bodies.map(stretch_value)),
			section(
				"loop_bodies",
				reader.loop_bodies.map(
					|body| record([("line", body.line.to_str()), ("first", body.first.to_str()), ("past", body.past.to_str())]),
				),
			),
			section("sites", reader.sites.map(site_value)),
			section("cost_claims", reader.cost_claims.map(costed_value)),
			section("loop_claims", reader.loop_claims.map(U64.to_str)),
			section("sizes", reader.sizes.map(text_value)),
			section(
				"functions",
				reader.functions.map(
					|function| record([("name", text_value(function.name)), ("first", function.first.to_str()), ("past", function.past.to_str())]),
				),
			),
			section(
				"bodies_typed",
				reader.bodies_typed.map(
					|body| record([("first", body.first.to_str()), ("past", body.past.to_str()), ("typed", bool_value(body.typed))]),
				),
			),
			section("edge_guards", reader.edge_guards.map(edge_guarded_value)),
			section(
				"owned_declared",
				reader.owned_declared.map(
					|owned| record([("index", owned.index.to_str()), ("fixed", bool_value(owned.fixed))]),
				),
			),
			section("parameter_holds", reader.parameter_holds.map(parameter_holds_value)),
			section(
				"argument_holds",
				reader.argument_holds.map(
					|argument| record([("index", argument.index.to_str()), ("hold", hold_value(argument.hold))]),
				),
			),
			section(
				"drafted",
				reader.drafted.map(
					|draft| record([("what", text_value(draft.what)), ("index", draft.index.to_str())]),
				),
			),
			"contracts\t${contracts_value(reader.contracts)}\n",
			section("contracted_functions", reader.contracted_functions.map(contracted_value)),
			section(
				"typed_names",
				reader.typed_names.map(
					|named| record([("index", named.index.to_str()), ("shape", shape_value(named.shape)), ("text", text_value(named.text))]),
				),
			),
			section("signatures", reader.signatures.map(signature_value)),
			section(
				"typed_parameters",
				reader.typed_parameters.map(
					|typed| record([("index", typed.index.to_str()), ("shape", shape_value(typed.shape))]),
				),
			),
			section("typed_fields", reader.typed_fields.map(typed_field_value)),
			section("tree_cuts", reader.tree_cuts.map(edit_value)),
			section("expects", reader.expects.map(expected_value)),
		],
		"",
	)

## A list field's section: its heading and count, then each item numbered.
section : Str, List(Str) -> Str
section = |field, items| {
	numbered = items.map_with_index(|item, index| "${field}\t${index.to_str()}\t${item}\n")
	"${field}\t${items.len().to_str()}\n${Str.join_with(numbered, "")}"
}

# ---- the grammar's forms ----------------------------------------------------

record : List((Str, Str)) -> Str
record = |fields| {
	written = fields.map(|(name, value)| "${name}=${value}")
	"{${Str.join_with(written, ", ")}}"
}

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
	Str.from_utf8($out) ?? crash "ReaderLines.text_value: the escapes keep a Str's characters whole"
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

# ---- the state's values -----------------------------------------------------

edit_value : { start : U64, end : U64, text : Str } -> Str
edit_value = |edit| record([("start", edit.start.to_str()), ("end", edit.end.to_str()), ("text", text_value(edit.text))])

stretch_value : { first : U64, past : U64 } -> Str
stretch_value = |stretch| record([("first", stretch.first.to_str()), ("past", stretch.past.to_str())])

use_value = |met|
	record(
		[
			("name", text_value(met.name)),
			("index", met.index.to_str()),
			("line", met.line.to_str()),
			("column", met.column.to_str()),
			("role", role_value(met.role)),
			("code", code_value(met.code)),
		],
	)

role_value = |role| match role {
	Read => "Read"
	Assigned => "Assigned"
	Updated => "Updated"
	Bound => "Bound"
	Field => "Field"
	FieldWritten => "FieldWritten"
	Shorthand => "Shorthand"
	Handed => "Handed"
}

code_value = |code| match code {
	Ordinary => "Ordinary"
	Ghostly => "Ghostly"
	Clausal => "Clausal"
}

site_value = |site| {
	kind = match site.kind {
		Called(method) => tagged("Called", [text_value(method)])
		Spread => "Spread"
		Grown(name) => tagged("Grown", [text_value(name)])
		GrownBy(name) => tagged("GrownBy", [text_value(name)])
	}
	record([("index", site.index.to_str()), ("kind", kind)])
}

costed_value = |costed| {
	body = match costed.body {
		Framed(frame) => tagged("Framed", [record([("open", frame.open.to_str()), ("close", frame.close.to_str())])])
		Unframed => "Unframed"
	}
	record(
		[
			("name", text_value(costed.name)),
			("claim", claim_value(costed.claim)),
			("body", body),
			("kind", function_kind_value(costed.kind)),
			("parameters", list_value(costed.parameters.map(checks_parameter_value))),
			("result_said", bool_value(costed.result_said)),
			("bound_to", text_value(costed.bound_to)),
		],
	)
}

claim_value = |claim| {
	over = match claim.over {
		Constant => "Constant"
		Over(sized) => tagged("Over", [record([("class", sized_class_value(sized.class)), ("size", claim_size_value(sized.size))])])
	}
	record(
		[
			("over", over),
			("token", claim.token.to_str()),
			("line", claim.line.to_str()),
			("column", claim.column.to_str()),
		],
	)
}

sized_class_value = |class| match class {
	Logarithmic => "Logarithmic"
	Linear => "Linear"
	Linearithmic => "Linearithmic"
	Quadratic => "Quadratic"
	Cubic => "Cubic"
}

## A KavaCostSize.ClaimSize, as the record it is.
claim_size_value = |size| {
	terms = size.terms.map(
		|term| match term {
			Plain(atom) => tagged("Plain", [atom_value(atom)])
			Difference(difference) => tagged("Difference", [record([("larger", atom_value(difference.larger)), ("smaller", text_value(difference.smaller))])])
		},
	)
	record([("text", text_value(size.text)), ("terms", list_value(terms))])
}

atom_value = |atom| {
	measure = match atom.measure {
		Value => "Value"
		Length => "Length"
	}
	record([("root", text_value(atom.root)), ("measure", measure)])
}

function_kind_value = |kind| match kind {
	Function => "Function"
	Method => "Method"
	Constructor => "Constructor"
	Arrow => "Arrow"
}

## A KavaChecks.Parameter.
checks_parameter_value = |parameter| {
	name = match parameter.name {
		Named(named) => tagged("Named", [text_value(named)])
		Patterned => "Patterned"
	}
	record(
		[
			("name", name),
			("shape", typed_value(parameter.shape)),
			("hold", hold_value(parameter.hold)),
			("rest", bool_value(parameter.rest)),
			("line", parameter.line.to_str()),
			("index", parameter.index.to_str()),
		],
	)
}

hold_value = |hold| match hold {
	Shared => "Shared"
	Owned => "Owned"
	Lent => "Lent"
	InOut => "InOut"
}

## `Typed(shape, "written")` or `Untyped`.
typed_value = |typed| match typed {
	Typed(shape, written) => tagged("Typed", [shape_value(shape), text_value(written)])
	Untyped => "Untyped"
}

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

edge_guarded_value = |guarded| {
	guards = guarded.guards.map(
		|guard|
			record(
				[
					("position", guard.position.to_str()),
					("test", text_value(guard.test)),
					("what", text_value(guard.what)),
					("line", guard.line.to_str()),
				],
			),
	)
	record([("name", text_value(guarded.name)), ("guards", list_value(guards))])
}

parameter_holds_value = |holds| {
	each = holds.holds.map(|held| record([("name", text_value(held.name)), ("hold", hold_value(held.hold))]))
	record([("site", holds.site.to_str()), ("holds", list_value(each))])
}

contracts_value = |contracts| match contracts {
	Proved => "Proved"
	Guarded => "Guarded"
}

contracted_value = |contracted| {
	parameters = contracted.parameters.map(
		|parameter| record([("name", text_value(parameter.name)), ("shape", typed_value(parameter.shape))]),
	)
	clauses = contracted.clauses.map(
		|clause| {
			word = match clause.word {
				Requires => "Requires"
				Ensures => "Ensures"
			}
			record([("word", word), ("text", text_value(clause.text)), ("at", clause.at.to_str())])
		},
	)
	record(
		[
			("site", contracted.site.to_str()),
			("name", text_value(contracted.name)),
			("parameters", list_value(parameters)),
			("clauses", list_value(clauses)),
		],
	)
}

signature_value = |signature| {
	parameters = signature.parameters.map(
		|parameter| record([("name", text_value(parameter.name)), ("shape", typed_value(parameter.shape)), ("rest", bool_value(parameter.rest))]),
	)
	result = match signature.result {
		Typed(shape, written) => tagged("Typed", [shape_value(shape), text_value(written)])
		Void => "Void"
		Untyped => "Untyped"
	}
	record([("site", signature.site.to_str()), ("parameters", list_value(parameters)), ("result", result)])
}

typed_field_value = |field|
	record(
		[
			("class_name", text_value(field.class_name)),
			("index", field.index.to_str()),
			("shape", shape_value(field.shape)),
			("initializer", stretch_value(field.initializer)),
		],
	)

expected_value = |expected| {
	span = expected.span
	place = |at| record([("line", at.line.to_str()), ("column", at.column.to_str())])
	span_value = record(
		[
			("start", span.start.to_str()),
			("end", span.end.to_str()),
			("first", place(span.first)),
			("past", place(span.past)),
		],
	)
	record([("keyword", expected.keyword.to_str()), ("past", expected.past.to_str()), ("span", span_value)])
}
