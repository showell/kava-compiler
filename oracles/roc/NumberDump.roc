app [main!] {
	js: "../js/roc/main.roc",
	pf: platform "../native/platform/main.roc",
}

# The `vm-numbers 1` printer (docs/VM.md, lane 3): the VM's number and value
# functions over a fixed table of inputs, a line a call, so the port's V1
# can be held to Roc's to the last bit:
#
#   number-dump <arithmetic|values|math|turtle>
#
# prints one group's lines. scripts/refresh_vm_numbers.shale writes each
# group to oracles/vm/numbers/<group>.txt; driver/compare_numbers.ml reads
# the inputs back from those lines, so this file is the table's one home.
#
# **THE FORMAT.** A line is tab-separated: the function's name, its
# arguments, `=>`, the answer. An argument is `f:<16 hex digits>` (an F64's
# bits), `u:<decimal>` (a U64) or `op:<Tag>` (an Ast.BinaryOperator). An
# answer part is `n:<hex>` and then, after a tab, NumberText.text_for of the
# number; `b:true` or `b:false`; `u:<decimal>` or `i:<decimal>`;
# `err:<Tag>`; or `t:<text>`, with `\`, a line break and a tab written `\\`,
# `\n` and `\t`.
#
# **WHAT IT REPEATS.** ValueRules is the js package's, called as it is. The
# Math functions are BuiltinRules', and the turtle's heading and direction
# Canvas's, which the package doesn't expose, so the lambdas are copied
# here; the VM gate (scripts/vm_oracles_gate.shale) checks that each line
# below is still a line of its file at the oracles' commit, so a change
# there is seen:
#
# copies BuiltinRules.roc: if number.is_nan() or number.is_infinite() or number == 0.0 {
# copies BuiltinRules.roc: number.div_floor_by(1.0)
# copies BuiltinRules.roc: |x| -BuiltinRules.floor(-x),
# copies BuiltinRules.roc: floored = BuiltinRules.floor(x)
# copies BuiltinRules.roc: if x - floored >= 0.5 {
# copies BuiltinRules.roc: if x < 0.0 and floored == -1.0 {
# copies BuiltinRules.roc: floored + 1.0
# copies BuiltinRules.roc: if x.is_nan() or x.is_infinite() {
# copies BuiltinRules.roc: x.div_trunc_by(1.0)
# copies BuiltinRules.roc: |x| x.abs(),
# copies BuiltinRules.roc: if x > 0.0 {
# copies BuiltinRules.roc: } else if x < 0.0 {
# copies BuiltinRules.roc: -1.0
# copies BuiltinRules.roc: if x < 0.0 {
# copies BuiltinRules.roc: x.sqrt()
# copies BuiltinRules.roc: |x| x.sin(),
# copies BuiltinRules.roc: |x| x.cos(),
# copies BuiltinRules.roc: |x| x.tan(),
# copies BuiltinRules.roc: |x| x.to_f32_wrap().to_f64(),
# copies BuiltinRules.roc: |x| x.atan(),
# copies Canvas.roc: normal_heading = |degrees| degrees - 360.0 * degrees.div_floor_by(360.0)
# copies Canvas.roc: if heading == 0.0 {
# copies Canvas.roc: { sin: 0.0, cos: 1.0 }
# copies Canvas.roc: } else if heading == 90.0 {
# copies Canvas.roc: { sin: 1.0, cos: 0.0 }
# copies Canvas.roc: } else if heading == 180.0 {
# copies Canvas.roc: { sin: 0.0, cos: -1.0 }
# copies Canvas.roc: } else if heading == 270.0 {
# copies Canvas.roc: { sin: -1.0, cos: 0.0 }
# copies Canvas.roc: radians = heading * 3.141592653589793 / 180.0
# copies Canvas.roc: { sin: radians.sin(), cos: radians.cos() }
#
# **IT IS BUILT FROM A COPY AT roc-js-interpreter's `kava-compiler-oracles/`**
# (scripts/refresh_vm_numbers.shale stages it there, builds it with that
# repository's tools/roc_build.shale and takes it away), so the header's
# paths are relative to that folder.
import pf.Echo
import js.ValueRules

main! : List(Str) => Try({}, [Exit(I8)])
main! = |arguments| match arguments.get(0) {
	Ok(group) if group == "arithmetic" => print_lines!(arithmetic_lines({}))
	Ok(group) if group == "values" => print_lines!(values_lines({}))
	Ok(group) if group == "math" => print_lines!(math_lines({}))
	Ok(group) if group == "turtle" => print_lines!(turtle_lines({}))
	_ => {
		Echo.write!("usage: number-dump <arithmetic|values|math|turtle>\n")
		Err(Exit(2))
	}
}

print_lines! : List(Str) => Try({}, [Exit(I8)])
print_lines! = |lines| {
	for line in lines {
		Echo.write!("${line}\n")
	}
	Ok({})
}

# ---- the inputs --------------------------------------------------------------

## A number from its text, as F64.from_str reads it (`nan`, `inf`, `-0`,
## `5e-324`).
num : Str -> F64
num = |text| F64.from_str(text) ?? crash "NumberDump.num: a number's text"

## The grid the binary operators run over, every pair.
grid : List(F64)
grid = [
	"0", "-0", "nan", "inf", "-inf", "1", "-1", "0.5", "-1.5", "0.1", "0.2", "3",
	"-7.25", "2147483647", "2147483648", "-2147483648", "4294967296", "4294967297",
	"9007199254740992", "1e21", "1e-7", "1.7976931348623157e308", "5e-324",
	"2.2250738585072014e-308",
].map(num)

## The grid and the edges of NumberText's ranges.
values : List(F64)
values = List.concat(
	grid,
	List.concat(
		[0.1 + 0.2],
		[
			"1e16", "1e17", "1e20", "999999999999999900000", "1.2345678901234568e20",
			"1e-6", "5e-7", "1.5e-7", "5.960464477539063e-8", "9007199254740994",
			"-9223372036854775808", "18446744073709551616", "2.225073858507201e-308",
			"-1e-7", "123.456", "-0.000001", "4294967295", "4294967295.5", "-4294967297",
			"1e300", "-1e300", "2.5", "-2.5", "0.49999999999999994", "-0.4", "-0.5",
			"16777217", "1e39", "1e-46", "3.4028234663852886e38",
		].map(num),
	),
)

## The radians the Math functions are swept over: k/16 for k in -160..160,
## and the argument reduction's edges.
angles : List(F64)
angles = {
	var $out = []
	var $k = 0.U64
	while $k < 321 {
		$out = $out.append(($k.to_f64() - 160.0) / 16.0)
		$k = $k + 1
	}
	pi = 3.141592653589793
	List.concat(
		$out,
		List.concat(
			[pi, pi / 2.0, pi / 4.0, pi * 2.0, -pi, pi * 3.0 / 2.0, pi * 100.0, pi * 1000000.0],
			["1e22", "-1e22", "1152921504606846976", "1e300", "1e-300", "1e10", "123456.789", "710", "-710"].map(num),
		),
	)
}

## The bases and the exponents of `**`.
bases : List(F64)
bases = ["0", "-0", "1", "-1", "2", "-2", "0.5", "10", "3", "-3", "1.0000001", "1e10", "inf", "-inf", "nan", "2.718281828459045", "7.25"].map(num)

exponents : List(F64)
exponents = ["0", "-0", "1", "-1", "2", "0.5", "-0.5", "3", "1.5", "0.3333333333333333", "10", "53", "-1074", "1024", "inf", "-inf", "nan", "0.1"].map(num)

## The turtle's headings: every quarter degree of [0, 360), some outside it,
## and turtle_spiral's (`turn(89)`, 90 times).
headings : List(F64)
headings = {
	var $out = []
	var $k = 0.U64
	while $k < 1440 {
		$out = $out.append($k.to_f64() / 4.0)
		$k = $k + 1
	}
	$k = 0
	while $k < 81 {
		$out = $out.append($k.to_f64() * 45.0 - 1800.0)
		$k = $k + 1
	}
	var $heading = 0.0
	for _ in List.repeat({}, 90) {
		$heading = normal_heading($heading + 89.0)
		$out = $out.append($heading)
	}
	List.concat($out, ["0.1", "-0.1", "359.99999999999994", "-0", "1e-300", "1e20", "nan", "inf", "37.5", "1000000.25"].map(num))
}

# ---- the copies of BuiltinRules' and Canvas's lambdas -----------------------

floor : F64 -> F64
floor = |number|
	if number.is_nan() or number.is_infinite() or number == 0.0 {
		number
	} else {
		number.div_floor_by(1.0)
	}

math_functions : List({ name : Str, function : F64 -> F64 })
math_functions = [
	{ name: "floor", function: floor },
	{ name: "ceil", function: |x| -floor(-x) },
	{
		name: "round",
		function: |x| {
			floored = floor(x)
			if x - floored >= 0.5 {
				if x < 0.0 and floored == -1.0 {
					-0.0
				} else {
					floored + 1.0
				}
			} else {
				floored
			}
		},
	},
	{
		name: "trunc",
		function: |x|
			if x.is_nan() or x.is_infinite() {
				x
			} else {
				x.div_trunc_by(1.0)
			},
	},
	{ name: "abs", function: |x| x.abs() },
	{
		name: "sign",
		function: |x|
			if x > 0.0 {
				1.0
			} else if x < 0.0 {
				-1.0
			} else {
				x
			},
	},
	{
		name: "sqrt",
		function: |x|
			if x < 0.0 {
				0.0 / 0.0
			} else {
				x.sqrt()
			},
	},
	{ name: "sin", function: |x| x.sin() },
	{ name: "cos", function: |x| x.cos() },
	{ name: "tan", function: |x| x.tan() },
	{ name: "fround", function: |x| x.to_f32_wrap().to_f64() },
	{ name: "atan", function: |x| x.atan() },
]

normal_heading : F64 -> F64
normal_heading = |degrees| degrees - 360.0 * degrees.div_floor_by(360.0)

direction : F64 -> { sin : F64, cos : F64 }
direction = |heading|
	if heading == 0.0 {
		{ sin: 0.0, cos: 1.0 }
	} else if heading == 90.0 {
		{ sin: 1.0, cos: 0.0 }
	} else if heading == 180.0 {
		{ sin: 0.0, cos: -1.0 }
	} else if heading == 270.0 {
		{ sin: -1.0, cos: 0.0 }
	} else {
		radians = heading * 3.141592653589793 / 180.0
		{ sin: radians.sin(), cos: radians.cos() }
	}

# ---- the groups --------------------------------------------------------------

operators = [
	{ name: "Add", operator: Add },
	{ name: "Subtract", operator: Subtract },
	{ name: "Multiply", operator: Multiply },
	{ name: "Divide", operator: Divide },
	{ name: "Remainder", operator: Remainder },
	{ name: "Power", operator: Power },
	{ name: "StrictEqual", operator: StrictEqual },
	{ name: "StrictNotEqual", operator: StrictNotEqual },
	{ name: "Less", operator: Less },
	{ name: "LessOrEqual", operator: LessOrEqual },
	{ name: "Greater", operator: Greater },
	{ name: "GreaterOrEqual", operator: GreaterOrEqual },
	{ name: "BitAnd", operator: BitAnd },
	{ name: "BitOr", operator: BitOr },
	{ name: "BitExclusiveOr", operator: BitExclusiveOr },
	{ name: "ShiftLeft", operator: ShiftLeft },
	{ name: "ShiftRight", operator: ShiftRight },
	{ name: "ShiftRightUnsigned", operator: ShiftRightUnsigned },
]

arithmetic_lines : {} -> List(Str)
arithmetic_lines = |{}| {
	var $out = []
	for named in operators {
		for x in grid {
			for y in grid {
				answer = value_text(ValueRules.arithmetic(named.operator, x, y))
				$out = $out.append(line("arithmetic", ["op:${named.name}", float_arg(x), float_arg(y)], answer))
			}
		}
	}
	for x in grid {
		for y in grid {
			strict = ValueRules.is_strictly_equal(Number(x), Number(y))
			same = ValueRules.is_same_value_zero(Number(x), Number(y))
			$out = $out.append(line("is_strictly_equal", [float_arg(x), float_arg(y)], bool_text(strict)))
			$out = $out.append(line("is_same_value_zero", [float_arg(x), float_arg(y)], bool_text(same)))
		}
	}
	$out
}

values_lines : {} -> List(Str)
values_lines = |{}| {
	var $out = []
	for x in values {
		arg = [float_arg(x)]
		text = match ValueRules.text_of([], Number(x)) {
			Ok(said) => "t:${escaped(said)}"
			Err(Unsupported(why)) => "err:Unsupported ${escaped(why)}"
		}
		$out = $out.append(line("text_of", arg, text))
		$out = $out.append(line("shown_value", arg, "t:${escaped(ValueRules.shown_value([], Number(x)))}"))
		$out = $out.append(line("bit_not", arg, number_text(ValueRules.bit_not(x))))
		$out = $out.append(line("is_truthy", arg, bool_text(ValueRules.is_truthy(Number(x)))))
		index = match ValueRules.index_of(Number(x)) {
			Ok(i) => "u:${i.to_str()}"
			Err(NotIndex) => "err:NotIndex"
		}
		$out = $out.append(line("index_of", arg, index))
		at = match ValueRules.at_index(Number(x), 10) {
			Ok(i) => "u:${i.to_str()}"
			Err(OutOfRange) => "err:OutOfRange"
		}
		$out = $out.append(line("at_index", [float_arg(x), "u:10"], at))
		relative = ValueRules.relative_index(Number(x), 10, 7)
		$out = $out.append(line("relative_index", [float_arg(x), "u:10", "u:7"], "u:${relative.to_str()}"))
		# The port's U64 and I64 stop at 2^62 (docs/builtins.md), so the band
		# [2^62, 2^64) is left out of the integer conversions.
		magnitude = x.abs()
		conversions = if magnitude >= 4611686018427387904.0 and magnitude < 18446744073709551616.0 {
			[]
		} else {
			floored_i64 = match x.floor_to_i64_try() {
				Ok(i) => "i:${i.to_str()}"
				Err(_) => "err:OutOfRange"
			}
			floored_u64 = match x.floor_to_u64_try() {
				Ok(i) => "u:${i.to_str()}"
				Err(_) => "err:OutOfRange"
			}
			truncated_u64 = match x.to_u64_try() {
				Ok(i) => "u:${i.to_str()}"
				Err(_) => "err:OutOfRange"
			}
			[
				line("floor_to_i64_try", arg, floored_i64),
				line("floor_to_u64_try", arg, floored_u64),
				line("to_u64_try", arg, truncated_u64),
			]
		}
		$out = List.concat($out, conversions)
	}
	# console.log of arrays of numbers: Inspect's grouping into columns.
	for items in arrays {
		shown = ValueRules.shown_value([Array(items.map(|item| Number(item)))], Reference(0))
		$out = $out.append(line("shown_array", items.map(float_arg), "t:${escaped(shown)}"))
	}
	$out
}

## Arrays of 7, 26 and 101 numbers of several widths, which console.log
## sets out in columns.
arrays : List(List(F64))
arrays = {
	var $middle = []
	var $long = []
	var $k = 0.U64
	while $k < 26 {
		$middle = $middle.append($k.to_f64() * 1.5 - 3.0)
		$k = $k + 1
	}
	$k = 0
	while $k < 101 {
		$long = $long.append($k.to_f64() / 3.0)
		$k = $k + 1
	}
	[["1", "22", "333", "0.1", "-0", "nan", "1e21"].map(num), $middle, $long]
}

math_lines : {} -> List(Str)
math_lines = |{}| {
	var $out = []
	for named in math_functions {
		function = named.function
		for x in List.concat(values, angles) {
			$out = $out.append(line(named.name, [float_arg(x)], number_text(function(x))))
		}
	}
	for x in bases {
		for y in exponents {
			$out = $out.append(line("power", [float_arg(x), float_arg(y)], number_text(ValueRules.power(x, y))))
		}
	}
	$out
}

turtle_lines : {} -> List(Str)
turtle_lines = |{}| {
	var $out = []
	for heading in headings {
		$out = $out.append(line("normal_heading", [float_arg(heading)], number_text(normal_heading(heading))))
		{ sin, cos } = direction(heading)
		$out = $out.append(line("direction", [float_arg(heading)], "${number_text(sin)}\t${number_text(cos)}"))
	}
	$out
}

# ---- the written form ----------------------------------------------------------

line : Str, List(Str), Str -> Str
line = |name, arguments, answer| "${name}\t${Str.join_with(arguments, "\t")}\t=>\t${answer}"

float_arg : F64 -> Str
float_arg = |x| "f:${f64_bits(x)}"

number_text : F64 -> Str
number_text = |x| match ValueRules.text_of([], Number(x)) {
	Ok(said) => "n:${f64_bits(x)}\t${escaped(said)}"
	Err(_) => crash "NumberDump.number_text: a number has a text"
}

bool_text : Bool -> Str
bool_text = |truth| if truth { "b:true" } else { "b:false" }

value_text : [Number(F64), Text(Str), Boolean(Bool), Null, Undefined, Reference(U64)] -> Str
value_text = |value| match value {
	Number(x) => number_text(x)
	Boolean(truth) => bool_text(truth)
	_ => crash "NumberDump.value_text: arithmetic answers a number or a boolean"
}

## An F64's 64 bits as 16 lowercase hex digits, most significant first
## (TokenLines.roc's f64_bits).
f64_bits : F64 -> Str
f64_bits = |value| {
	var $rest = value.to_bits()
	var $digits = []
	for _ in List.repeat({}, 16) {
		$digits = List.concat([hex_digit($rest.rem_by(16).to_u8_wrap())], $digits)
		$rest = $rest.div_trunc_by(16)
	}
	Str.from_utf8($digits) ?? crash "NumberDump.f64_bits: hex digits are ASCII"
}

hex_digit : U8 -> U8
hex_digit = |digit| if digit < 10 {
	'0' + digit
} else {
	'a' + digit - 10
}

escaped : Str -> Str
escaped = |text| {
	backslashes = Str.join_with(text.split_on("\\"), "\\\\")
	breaks = Str.join_with(backslashes.split_on("\n"), "\\n")
	Str.join_with(breaks.split_on("\t"), "\\t")
}
