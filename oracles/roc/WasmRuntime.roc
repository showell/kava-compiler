app [main!] {
	pf: platform "../native/platform/main.roc",
}

# The `wasm-runtime 1` printer (the wasm design's tier R, step W2): the
# runtime every compiled kava module links in, as roc-js-interpreter's
# wasm/roc builds it, printed so the OCaml's wasm/runtime.ml and its
# routines can be held to it byte for byte:
#
#   wasm-runtime
#
# **IT IS BUILT FROM A COPY AT roc-js-interpreter's `kava-compiler-wasm-runtime/`**
# (scripts/refresh_wasm_runtime_oracle.shale stages it there beside copies
# of wasm/roc's runtime modules, taken by `git show` at the commit it seeds
# from, builds it with that repository's tools/roc_build.shale and takes it
# all away), so the modules it imports are those copies and the header's
# path is relative to that folder.
#
# **THE FORMAT**, one fact a line, fields split by a tab:
#
#   wasm-runtime 2
#   constant <text> <n>  Number's stop text's address (Arguments.roc)
#   area-bytes heap=<0|1> numbers=<0|1> <hex>
#   body first=<n> area=<n> numbers=<0|1> frees=<0|1> <offset> <name> <signature> <locals> <hex>
#   kept first=<n> heap=<0|1> frees=<0|1> calls=<8 bits> <routines> <area length>
#   arguments first=<n> area=<n> uses=<argv><number> <index> <name> <signature> <locals> <hex>
#   reads first=<n> area=<n> <index> <name> <signature> <locals> <hex>
#
# **Two points** (POINTS): every body, argument and read line is printed
# with the block at two places, `first` its first routine's function index
# and `area` the area's address, so an address or an index written as a
# constant, rather than from `first` or `area`, differs at one of them; the
# second's are past one LEB128 byte's reach, so the immediates' widths
# move too.
#
# - `area-bytes`: the area's bytes (Printing.runtime's `area_bytes`), which
#   no point moves, for a module with a heap or not; `numbers=1` is a
#   module that keeps NumberText (a number printed, or a trap reached), so
#   the area holds its table.
# - `body`: each of the 42 routines of the block, at its offset from
#   `first`, under a heap with or without frees (Arrays.roc's `Frees`).
#   `numbers=1` is a module that makes every deciding call, so every
#   routine is a body and NumberText's table is in the area, which moves
#   the strings' addresses; `numbers=0` one that calls only the remainder
#   and boolean_print, so NumberText and the numbers' printing are stubs.
# - `kept`: at the first point, for every subset of the eight calls that
#   decide what a module gets (`calls`, a bit each, in the order of
#   deciding_calls below, 1 called), each routine as `b` (its body) or `s`
#   (a stub, `unreachable` alone), and the area's length.
# - `arguments`: Arguments.roc's routines for each use, at
#   first + 42 + index, given Lower.roc's places for them.
# - `reads`: Strings.roc's three reads.
#
# A signature is `(<types>)->(<types>)`, a type `i32`, `i64`, `f32` or
# `f64`, split by commas; locals are the types split by commas, or `-`. A
# body's hex is its instructions' bytes, two lowercase digits a byte, no
# locals and no closing `end` (the Roc writes each local as its own group,
# where the OCaml groups runs; the locals line holds them either way).
import pf.Echo
import Arguments
import Printing
import Strings
import Wasm

main! : List(Str) => Try({}, [Exit(I8)])
main! = |_arguments| {
	for line in all_lines({}) {
		Echo.write!("${line}\n")
	}
	Ok({})
}

Point : { first : U64, area : U64 }

## The two places the block is printed at.
points : List(Point)
points = [{ first: 4, area: 128 }, { first: 7, area: 4096 }]

constant_at : U64
constant_at = 8

## The calls that decide what a module gets, in the `kept` lines' bit order.
deciding_calls : U64 -> List(U64)
deciding_calls = |first| {
	own = first + Printing.first_offset
	[
		own + Printing.print_number_routine,
		own + Printing.write_number_routine,
		first + Strings.number_joined_routine,
		own + Printing.remainder_routine,
		own + Printing.print_boolean_routine,
		own + Printing.write_boolean_routine,
		own + Printing.trap_routine,
		first + Strings.slice_routine,
	]
}

point_text : Point -> Str
point_text = |{ first, area }| "first=${first.to_str()}\tarea=${area.to_str()}"

all_lines : {} -> List(Str)
all_lines = |{}| {
	var $out = [
		"wasm-runtime 2",
		"constant\t${Arguments.number_text}\t${constant_at.to_str()}",
	]
	start = points.get(0) ?? crash "WasmRuntime: a first point"
	for heap in [False, True] {
		for numbered in [False, True] {
			called = if numbered { deciding_calls(start.first) } else { [] }
			made = Printing.runtime({ first: start.first, area: start.area, heap, frees: True, calls: called })
			$out = $out.append("area-bytes\theap=${bit(heap)}\tnumbers=${bit(numbered)}\t${hex(made.area_bytes)}")
		}
	}
	for point in points {
		first = point.first
		own = first + Printing.first_offset
		for numbered in [False, True] {
			for frees in [False, True] {
				called = if numbered {
					deciding_calls(first)
				} else {
					[own + Printing.remainder_routine, own + Printing.print_boolean_routine]
				}
				made = Printing.runtime({ first, area: point.area, heap: True, frees, calls: called })
				var $index = 0
				for routine in made.routines {
					name = Printing.routine_names.get($index) ?? crash "WasmRuntime: a routine has a name"
					$out = $out.append("body\t${point_text(point)}\tnumbers=${bit(numbered)}\tfrees=${bit(frees)}\t${$index.to_str()}\t${name}\t${routine_text(routine)}")
					$index = $index + 1
				}
			}
		}
	}
	for heap in [False, True] {
		for frees in [False, True] {
			var $mask = 0
			while $mask < 256 {
				called = chosen_calls(start.first, $mask)
				made = Printing.runtime({ first: start.first, area: start.area, heap, frees, calls: called })
				kinds = made.routines.map(|routine| if is_stub(routine) { 's' } else { 'b' })
				kinds_text = Str.from_utf8(kinds) ?? crash "WasmRuntime: kinds are ASCII"
				$out = $out.append("kept\tfirst=${start.first.to_str()}\theap=${bit(heap)}\tfrees=${bit(frees)}\tcalls=${mask_text($mask)}\t${kinds_text}\t${made.area_bytes.len().to_str()}")
				$mask = $mask + 1
			}
		}
	}
	for point in points {
		first = point.first
		own = first + Printing.first_offset
		for uses in [{ arguments: True, numbers: False }, { arguments: False, numbers: True }, { arguments: True, numbers: True }] {
			routines = Arguments.routines({
				uses,
				allocate: first + Strings.allocate_routine,
				new_array: first + Strings.routines_count + 0,
				value_push: first + Strings.routines_count + 6,
				sizes_import: 2,
				values_import: 3,
				global: 1,
				trap: own + Printing.trap_routine,
				constants: Dict.from_list([(Arguments.number_text, constant_at)]),
			})
			var $index = 0
			for routine in routines {
				name = Arguments.routine_names.get($index) ?? crash "WasmRuntime: an argument routine has a name"
				$out = $out.append("arguments\t${point_text(point)}\tuses=${bit(uses.arguments)}${bit(uses.numbers)}\t${$index.to_str()}\t${name}\t${routine_text(routine)}")
				$index = $index + 1
			}
		}
		var $read = 0
		for routine in Strings.reads_routines(first + Strings.allocate_routine) {
			name = Strings.reads_names.get($read) ?? crash "WasmRuntime: a read has a name"
			$out = $out.append("reads\t${point_text(point)}\t${$read.to_str()}\t${name}\t${routine_text(routine)}")
			$read = $read + 1
		}
	}
	$out
}

## The calls a `kept` line's mask names: bit k (from the lowest) is
## deciding_calls' k.
chosen_calls : U64, U64 -> List(U64)
chosen_calls = |first, mask| {
	var $rest = mask
	var $out = []
	for call in deciding_calls(first) {
		if $rest.rem_by(2) == 1 {
			$out = $out.append(call)
		}
		$rest = $rest.div_trunc_by(2)
	}
	$out
}

mask_text : U64 -> Str
mask_text = |mask| {
	var $rest = mask
	var $out = []
	for _ in List.repeat({}, 8) {
		$out = $out.append(if $rest.rem_by(2) == 1 { '1' } else { '0' })
		$rest = $rest.div_trunc_by(2)
	}
	Str.from_utf8($out) ?? crash "WasmRuntime: bits are ASCII"
}

bit : Bool -> Str
bit = |truth| if truth { "1" } else { "0" }

## A stub: no locals, and its body the one instruction `unreachable`.
is_stub : Strings.Routine -> Bool
is_stub = |routine| routine.locals.is_empty() and body_bytes(routine) == [0x00]

routine_text : Strings.Routine -> Str
routine_text = |routine| {
	parameters = types_text(routine.signature.parameters)
	results = types_text(routine.signature.results)
	locals = if routine.locals.is_empty() { "-" } else { types_text(routine.locals) }
	"(${parameters})->(${results})\t${locals}\t${hex(body_bytes(routine))}"
}

types_text : List(Wasm.ValueType) -> Str
types_text = |types| Str.join_with(types.map(type_text), ",")

type_text : Wasm.ValueType -> Str
type_text = |value_type| match value_type {
	I32 => "i32"
	I64 => "i64"
	F32 => "f32"
	F64 => "f64"
}

## A routine's instructions' bytes, by Wasm.roc's own writer: the module of
## that one function, its code section's one entry, less the entry's size,
## its locals (Wasm.roc writes each as a group of one: a count byte 1 and
## its type) and the body's closing `end`.
body_bytes : Strings.Routine -> List(U8)
body_bytes = |routine| {
	bytes = Wasm.module_bytes({
		types: [routine.signature],
		function_imports: [],
		functions: [{ type_index: 0, locals: routine.locals, instructions: routine.instructions }],
		tables: [],
		memories: [],
		globals: [],
		exports: [],
		element_segments: [],
		data_segments: [],
	})
	# The sections after the header: type, function, code, each an id and a
	# size; the code section is the last.
	var $at = 8
	var $code = 0
	while $at < bytes.len() {
		id = bytes.get($at) ?? crash "WasmRuntime: a section id"
		sized = unsigned_at(bytes, $at + 1)
		if id == 10 {
			$code = sized.next
		}
		$at = sized.next + sized.value
	}
	count = unsigned_at(bytes, $code)
	entry_size = unsigned_at(bytes, count.next)
	locals = unsigned_at(bytes, entry_size.next)
	start = locals.next + 2 * locals.value
	ending = entry_size.next + entry_size.value - 1
	bytes.drop_first(start).take_first(ending - start)
}

## The unsigned LEB128 at `at`: its value, and the place after it.
unsigned_at : List(U8), U64 -> { value : U64, next : U64 }
unsigned_at = |bytes, at| {
	var $value = 0
	var $scale = 1
	var $place = at
	var $more = True
	while $more {
		byte = bytes.get($place) ?? crash "WasmRuntime: a LEB128 byte"
		$value = $value + (byte.rem_by(128).to_u64()) * $scale
		$scale = $scale * 128
		$place = $place + 1
		$more = byte >= 128
	}
	{ value: $value, next: $place }
}

hex : List(U8) -> Str
hex = |bytes| {
	var $out = []
	for byte in bytes {
		$out = $out.append(hex_digit(byte.div_trunc_by(16))).append(hex_digit(byte.rem_by(16)))
	}
	if $out.is_empty() {
		"-"
	} else {
		Str.from_utf8($out) ?? crash "WasmRuntime: hex digits are ASCII"
	}
}

hex_digit : U8 -> U8
hex_digit = |nibble| if nibble < 10 { '0' + nibble } else { 'a' + nibble - 10 }
