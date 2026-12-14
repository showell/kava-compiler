# The builtins the parser calls

This is the allow-list for the support library: the Roc builtins that the
parser's eight modules call (Lexer, NumberText, ParserBasics, Parser,
ClassDesugaring, ScopeLayout, Resolve, Ast), each with its meaning in Roc
and its home in the OCaml library. The library implements exactly these. A
builtin not listed here is absent from the library, so transpiled code that
calls it fails to compile.

**Sources.** "Use" names a call site in the kava compiler's Roc
(`js/roc/<Module>.roc:<line>`). "Roc" names the builtin's declaration in
the pinned Roc, 0.1.0_RC1 (commit `15177e91`), in
`src/build/roc/Builtin.roc` unless another file is named. A declaration
with no body there is implemented in Zig, under `src/builtins/`.
**History.** The transpiler (transpiler/), port/ and generated/ that this
doc names were deleted with the scaffolding at f490236, as were the
probes (scripts/probe_kava.shale) and scripts/transpile.shale; they stay
in git history. Where this doc speaks of them in the present, it records
the lane that used them.

**Error tags.** Each builtin that can fail has its own error type in
OCaml, an ordinary variant named for the builtin, whose constructor is
Roc's tag in OCaml's constructor style (docs/PLAN.md, "Names": OutOfBounds
is `Out_of_bounds`), inside `Stdlib.result`: `Rlist.get_error =
Out_of_bounds`, `Rlist.first_error` and `Rlist.last_error` (both
`List_was_empty`), `Rlist.find_first_error = No_match`,
`Rstr.split_first_error = No_delimiter`, `Rstr.from_utf8_error = Bad_utf8 of
bad_utf8` (its `problem` an ordinary variant, `Rstr.utf8_problem`),
`Rdict.get_error = Key_not_found`, and `I64.from_str_error` and
`F64.from_str_error` (both `Bad_num_str`). Roc gives find_first and
split_first one tag, `NotFound`; here each has its own name, and
port/names.txt says which, keyed by the builtin. The
library has no polymorphic variants. Where Roc merges error tags across
`?`, the transpiled code declares a named variant for the merged set and
maps each builtin's error into it.

**Crashes.** Where Roc crashes, the library raises `Roc.Crash.Crash`, with
a reason. It raises the same exception where the port refuses something Roc
accepts (`Crash.unsupported`, `Crash.past_63_bits`), so no program goes on
with an answer Roc would not give.

**Ground truth.** Where these notes give an output, the tests hold the
library to what the pinned Roc's `roc repl` printed for it: F64.to_str,
F64.from_str, I64.from_str, Str.from_utf8's problems and Str.split_first.

## List: `Roc.Rlist`

A Roc `List` is a value: changing it gives a new list and leaves the old one
as it was. The lexer appends once per token and once per byte of a string
(Lexer.roc:229, :433, :471), so a copy on each append would be quadratic.
`Rlist` is a persistent vector: get, set and append in O(log n).

| Builtin | Roc meaning | Use | Roc |
|---|---|---|---|
| `List.len` | the number of items, a U64 | Lexer.roc:95 | :3897 |
| `List.is_empty` | `len == 0` | NumberText.roc:95 | :3911 |
| `List.get` | the item at an index, `Err(OutOfBounds)` at or past the end | Lexer.roc:110, ParserBasics.roc:92 | :4415 |
| `List.first` | the first item, `Err(ListWasEmpty)` when empty | Resolve.roc:68 | :4401 |
| `List.last` | the last item, `Err(ListWasEmpty)` when empty | Lexer.roc:608 | :5330 |
| `List.find_first` | the first item the predicate accepts, `Err(NotFound)` when none | Lexer.roc:581 | :5482 |
| `List.any` | whether the predicate accepts any item, first to last, stopping at the first | Parser.roc:192 | :5281 |
| `List.all` | whether the predicate accepts every item, first to last, stopping at the first it refuses; `True` when empty | kava/roc/KavaReaderFunctions.roc:56, KavaCoercions.roc:318 | :4739 |
| `List.sort_with` | the items in the comparator's order, ties in their input order (stable: Builtin.roc's `sort_impl`, as its `sort_by` says); the comparator answers `[Before, Same, After]`, a union each module names for itself, so `Rlist.sort_with ~before ~same` is told which constructors are which (translate.ml's `sort_with` rule) | kava/roc/Edits.roc:126, KavaTypes.roc:72 | `sort_with` |
| `List.contains` | whether an item equals the value (`List.any` with `==`) | Lexer.roc:79, Parser.roc:499 | :5300 |
| `List.starts_with` | whether the first `len(prefix)` items equal the prefix; an empty prefix always | Lexer.roc:581 | :5260 |
| `List.sublist` | the items from `start`, at most `len` of them; clamped at the end, so a start past the end gives `[]` (Zig) | Lexer.roc:236, :580 | :5381 |
| `List.drop_first` | `sublist({ start: n, len: len(list) })`; `[]` when `n` passes the end | NumberText.roc:47 | :5458 |
| `List.take_first` | the first `n` items, all of them when fewer (`sublist({ start: 0, len: n })`) | kava/roc/KavaReaderGrammar.roc | `take_first` |
| `List.drop_last` | the first `len - n` items; `[]` when `n >= len` | Lexer.roc:613 | :5471 |
| `List.drop_if` | the items the predicate refuses, in order | ClassDesugaring.roc:481 | :4796 |
| `List.drop_at` | the list without the item at an index; unchanged when the index is out of bounds | kava/roc/KavaOwnershipHandlings.roc | `drop_at` (the box's Roc checkout, d6312ed7) |
| `List.join` | each list's items, the lists in order | kava/roc/KavaOwnership.roc (`blanked_text`) | `join` (the box's Roc checkout, d6312ed7) |
| `List.keep_if` | the items the predicate accepts, in order | kava/roc/Edits.roc:137 | `keep_if` |
| `List.repeat` | `n` copies of an item | NumberText.roc:80 | :5672 |
| `List.concat` | the first list's items, then the second's | Ast.roc:200, Lexer.roc:430 | :4007 |
| `List.append` | the list with one item added at the end | Lexer.roc:229, :433 | :4270 |
| `List.set` | the list with the item at an index replaced, `Err(OutOfBounds)` at or past the end (`Rlist.set_error`); the path copied, O(log n) | kava/roc/Edits.roc (`blank_additions`) | `set` (read at the box's Roc checkout, d6312ed7) |
| `List.walk` (as the fold) | the accumulator through every item, first to last: `Rlist.fold_left f init list`, which the transpiler writes for a `var` assigned only in a `for` | AstLines.roc:120 | |
| `List.map` | a new list of the function applied to each item, in order | Resolve.roc:78 | :4599 |
| `List.is_eq` (`==`) | the same length and equal items at each index | (`==` on lists in records and tags) | :4229 |

The language needs four more things from `Rlist` that are not calls: a list
literal (`[a, b]`), iteration in order (`for x in list`, Ast.roc:197,
Lexer.roc:383), equality (`==`, above), and a match of list patterns
(`[word, "length"] => ...`, KavaCostSize.roc:41). Their homes are
`Rlist.of_list`, `Rlist.iter`, `Rlist.equal` and `Rlist.to_list` (the
items as an OCaml list, which the match's `[word; "length"]` patterns
read; translate.ml's `match_patterns`). Equality is `Rlist.equal ~eq` and nothing
else: the transpiler supplies each item type's `is_eq`, and so it does for
`contains` and `starts_with`, which compare in Roc's order.

**A known cost.** Roc's `sublist`, `drop_first` and `drop_last` take a
slice in O(1). Here they rebuild the list, in O(k log k) for k items kept.
The parser uses them only on short lists (four bytes at Lexer.roc:580, a
number's digits, the open templates).

## Str: `Roc.Rstr`

A Roc `Str` is UTF-8 bytes, always valid; an OCaml `string` is bytes. The
library keeps a Str as an OCaml string that is valid UTF-8, which only
`from_utf8` has to check.

| Builtin | Roc meaning | Use | Roc |
|---|---|---|---|
| `Str.to_utf8` | the bytes, as a `List(U8)` | Lexer.roc:78 | :2711 |
| `Str.from_utf8` | the Str of the bytes, or `Err(BadUtf8({ problem, index }))` when they are not valid UTF-8 | Lexer.roc:235, :437 | :2746 |
| `Str.count_utf8_bytes` | the number of bytes | Lexer.roc:592 | :2540 |
| `Str.is_empty` | whether it has no bytes | kava/roc/Edits.roc:153 | :2258 |
| `Str.split_first` | the parts before and after the first occurrence of the delimiter, or `Err(NotFound)`; an empty delimiter splits at 0 | NumberText.roc:34, :41 | :2461 |
| `Str.split_on` | the parts around each occurrence of the separator, empty parts kept; `[s]` for an empty separator (Builtin.roc's examples, and the repl's) | kava/roc/KavaCostSize.roc:24, :39 | `split_on` |
| `Str.contains` | whether the needle occurs in the text; an empty needle always (the repl's) | kava/roc/KavaReaderClaims.roc | `contains` |
| `Str.starts_with` | whether the bytes begin with the prefix's | ClassDesugaring.roc:237 | :2384 |
| `Str.join_with` | the parts with the separator between each two | TokenLines.roc:67 | |
| `Str.concat` | the two Strs one after the other; also what `"${a}b"` interpolation builds | Parser.roc:1960, NumberText.roc:100 | :2267 |
| `Str.is_eq` (`==`) | the same bytes | Lexer.roc:585 | :2931 |

## Numbers: `Roc.U8`, `Roc.U32`, `Roc.U64`, `Roc.I64`, `Roc.F64`

Roc's integer `plus`, `minus` and `times` crash when the answer does not fit
the type (the `_wrap` and `_saturated` forms are the ones that don't);
`div_*_by` and `rem_by` crash on a zero divisor (`src/builtins/num.zig`).
OCaml's `int` has 63 bits and wraps silently, so every operator here is a
checked function. Each type's operators include the comparisons
(`is_eq`, `is_lt`, `is_lte`, `is_gt`, `is_gte`: `==`, `<`, `<=`, `>`, `>=`).

| Builtin | Roc meaning | Use | Roc |
|---|---|---|---|
| `U8.plus`, `U8.minus` | `+`, `-`; crash outside 0..255 (`byte - '0'`) | Lexer.roc:331, :333 | :7377, :7429 |
| `U8` comparisons | | Lexer.roc:316, :332 | :7271-:7308 |
| `U8.div_trunc_by`, `U8.rem_by` | quotient and remainder; crash on 0 | TokenLines.roc:136 | |
| `U8.to_u32` | widening | Lexer.roc:366, :388 | :7917 |
| `U8.to_f64` | exact | Lexer.roc:317 | :7934 |
| `U32.plus`, `U32.times` | `+`, `*`; crash outside 0..2^32-1 | Lexer.roc:366, :388, :411 | :10778, :10859 |
| `U32.div_trunc_by`, `U32.rem_by` | quotient and remainder; crash on 0 | Lexer.roc:411, :415 | :10962, :10968 |
| `U32.to_u8_wrap` | the low 8 bits | Lexer.roc:409 | :11367 |
| `U32.to_i32_wrap` | the same 32 bits read as an I32 (3000000000 is -1294967296) | js/roc/ValueRules.roc:718, :748 | `to_i32_wrap` (read at the box's Roc checkout) |
| `U32.bitwise_and`, `_or`, `_xor`, `_not` | bit by bit, within 32 bits | js/roc/ValueRules.roc:706-:756 | `bitwise_and` and the rest |
| `U32.shl_wrap`, `U32.shr_zf_wrap` | shifts, the count modulo 32 (`shl_wrap(1, 32)` is 1), bits past 32 lost, zeros filling a right shift | js/roc/ValueRules.roc:715, :721 | `shl_wrap`, `shr_zf_wrap` |
| `I32.shr_wrap` | the arithmetic right shift, the count modulo 32 (`shr_wrap(-32, 2)` is -8); `Roc.I32`, an OCaml int | js/roc/ValueRules.roc:718 | `shr_wrap` |
| `I32.to_f64` | exact | js/roc/ValueRules.roc:718, :748 | `to_f64` |
| `U32` comparisons | | Lexer.roc:398, :408 | :10673-:10709 |
| `U64.plus`, `U64.minus` | `+`, `-`; crash outside 0..2^64-1 (`tokens.len() - 1` on an empty list crashes) | Lexer.roc:98, ParserBasics.roc:341 | :12579, :12631 |
| `U64.min` | the smaller | ParserBasics.roc:341 | :12568 |
| `U64.div_trunc_by` (`//`) | the quotient, toward zero; crashes on 0 (its example: 7 by 2 is 3) | js/roc/Heap.roc:388 | `div_trunc_by` (read at the box's Roc checkout) |
| `U64.minus_saturated` | `a - b`, or 0 below 0 | Lexer.roc:626 | :12653 |
| `U64.to_str` | decimal | TokenLines.roc:60 | |
| `U64.to_i64_wrap` | the same 64 bits read as an I64 | NumberText.roc:48, :78 | :13186 |
| `U64` comparisons | | Lexer.roc:95, NumberText.roc:69 | :12474-:12510 |
| `I64.plus`, `I64.minus` | `+`, `-`; crash outside -2^63..2^63-1 | NumberText.roc:48, :87 | :13510, :13571 |
| `I64.negate` | unary `-`; crashes on -2^63 | NumberText.roc:85 | :13495 |
| `I64.abs` | crashes on -2^63 | NumberText.roc:100 | :13504 |
| `I64.to_u64_wrap` | the same 64 bits read as a U64 | NumberText.roc:80, :82 | :14254 |
| `I64.to_str` | decimal, `-` for negatives | NumberText.roc:100 | :13346 |
| `I64.from_str` | `Err(BadNumStr)` unless the text is an I64; below | NumberText.roc:37 | :14036 |
| `I64` comparisons | | NumberText.roc:79, :88 | :13381-:13417 |
| `F64.plus`, `F64.times`, `F64.negate` | IEEE 754 | Lexer.roc:317, NumberText.roc:22 | :18921, :18935, :18803 |
| `F64` comparisons, `F64.is_eq` | IEEE 754: `nan == nan` is false, `-0.0 == 0.0` is true | NumberText.roc:14, :19 | :18710-:18768 |
| `F64.is_nan`, `F64.is_infinite` | | NumberText.roc:11, :13 | :18616, :18627 |
| `F64.div_by` (`/`) | IEEE 754 division: `0.0 / 0.0` is NaN, `1.0 / 0.0` infinity, `1.0 / -0.0` minus infinity (its example: 10.0 by 4.0 is 2.5) | js/roc/ValueRules.roc:695, Inspect.roc:125 | `div_by` (read at the box's Roc checkout) |
| `F64.div_floor_by` | `floor(a / b)` | Parser.roc:1572 | :18960 |
| `F64.div_trunc_by` | `trunc(a / b)`, toward zero (its examples: 7.5 by 2.0 is 3, -7.5 by 2.0 is -3) | kava/roc/KavaTypingSyntax.roc:61 | :18952 |
| `F64.to_u64_try` | truncated toward zero; `Err(OutOfRange)` (`F64.to_u64_try_error`) for NaN, the infinities, and a truncated value below 0 or at or past 2^64, so -0.5 is `Ok(0)` (numeric_conversions.zig's `floatToIntTry`); from 2^62 the port crashes, past 63 bits | kava/roc/KavaTypingSyntax.roc | `to_u64_try` (read at the box's Roc checkout, d6312ed7) |
| `F64.to_str` | below | NumberText.roc:33 | :18588 |
| `F64.from_str` | below | Lexer.roc:301 | :19244 |

**`F64.to_str`** (`src/builtins/compiler_rt_128.zig:789`,
`formatFloatDecimal`) takes Ryu's shortest round-trip digits and lays them
out so: any NaN is `nan`; infinities are `inf` and `-inf`; zero is `0` or
`-0`; with `dp` the place of the decimal point after the first digit
(digits × 10^(dp - count)), `dp > 16` or `dp <= -4` gives `d.ddde-5` or
`de21` (no `+`, no leading zeros in the exponent, no `.` with one digit);
`dp <= 0` gives `0.000ddd`; otherwise the digits with the point inside, or
padded with zeros, and never a trailing `.0`. So `1e21` is `1e21`,
`123456789012345680000.0` is `1.2345678901234568e20`, `5e-324` is
`5e-324`, `0.0001` is `0.0001` and `0.00001` is `1e-5`.

**`F64.from_str`** (`src/builtins/num.zig:271`, `parseFloatSlice`, and
`:291`, `floatPrefixLen`) takes the whole text as one float token: an
optional sign, then a decimal mantissa (`D+`, `D+.D*` or `.D+`) with an
optional `e`/`E` exponent, or a hexadecimal one (`0x`, with a `p`
exponent), or `inf`, `infinity` or `nan` in any case. An `_` is accepted
between two digits. A finite token that rounds to infinity is refused
(`1e999`). OCaml's `float_of_string` differs on every one of these edges, so
the library scans the token itself.

**`I64.from_str`** (`src/builtins/num.zig:206`, `intPrefixLen`) reads an
optional sign, then decimal digits with `_` only between two digits, then
an optional exponent (`1e3` is 1000). It also reads a radix token instead
(`0b`, `0o`, `0x`). The parser reads only F64.to_str's exponents with it.
So the port reads the plain decimal form exactly, and refuses the exponent
and radix forms with `Crash.unsupported`.

**Open decision for the backends: 64-bit integers.** The port holds U64
and I64 in OCaml's 63-bit `int`. Any answer that would leave that range
raises `Crash.past_63_bits` ("past 63 bits: not supported by the port
yet") and is never wrapped, but for a transpiled U64 or I64 literal past
2^62 - 1, which the transpiler writes raw (transpiler/translate.ml's `Integer` case).
OCaml (4.14, checked 2026-12-14) reads such a literal by its spelling: a
decimal 2^62 as min_int, a larger decimal refused at compile time; a hex
literal up to 2^63 - 1 accepted and wrapped silently (`0x7FF8000000000000`
reads as -2251799813685248), a larger one refused. That covers a U64 sum past 2^62 - 1, any I64
overflow, a negative I64's `to_u64_wrap`, and `from_str` of a value past 63
bits. The parser never comes near these values. The compiler's backends will
need full 64-bit integers (`Int64`, or a wider representation), and that
choice is still open.

## Dict and Set: `Roc.Rdict`, `Roc.Rset`

The parser's Dicts are `Dict(Str, U64)` (Resolve.roc:20) and its Sets hold
Strs (ScopeLayout.roc:27, ClassDesugaring.roc:490). The Set is polymorphic
since kava's reader holds a `Set(U64)` of token indices
(KavaReaderExpects.roc), and the Dict since kava's ownership walk keys its
callees by a `{ scope, index }` Variable (KavaOwnershipTypes.roc): each a
persistent AVL tree ordered by OCaml's `compare`, which tells Strs, whole
numbers and records of them apart exactly as Roc's `==` does. So the
transpiler writes a Set of Str, U8, U32, U64 or I64 as `<item> Rset.t`, and
a Dict keyed by one of those or by a declared record of only those
(translate.ml's `is_compare_key`) as `(<key>, <value>) Rdict.t`; it refuses
any other (F64's nan). Nothing iterates over either yet, so Roc's
insertion order is unobservable here; a Set or Dict iterated over needs
that order first.

No `front_end/` module uses `Rdict` now: the hand-owned Resolve keeps its
scopes in a `Map.Make (String)` of its own.

| Builtin | Roc meaning | Use | Roc |
|---|---|---|---|
| `Dict.empty` | no entries | Resolve.roc:26 | :6257 |
| `Dict.insert` | the entry added, replacing the key's old value | Resolve.roc:30 | :6406 |
| `Dict.get` | the key's value, `Err(KeyNotFound)` when absent | Resolve.roc:47, :59 | :6360 |
| `Dict.contains` | whether the key has a value | Resolve.roc:29 | :6390 |
| `Set.empty` | no items | ScopeLayout.roc:28 | :6892 |
| `Set.insert` | the item added | ScopeLayout.roc:38 | :6920 |
| `Set.contains` | whether the item is in | ScopeLayout.roc:33 | :6915 |
| `Set.from_list` | the list's items | ScopeLayout.roc:27 | :6962 |

## Support types the transpiler adds

Not Roc builtins: types the transpiler writes in place of a Roc type, where
a rule of its own makes the code faster without changing what it means.
This is an allow-list too: each is named here with the rule that uses it.

| Type | What it stands for | The rule that writes it |
|---|---|---|
| `Rbuilder.t` (`of_string`, `append`, `contents`) | a Str only ever appended to and read at the end; AstLines' `Lines.out` | transpiler/string_builders.ml |

**`Rbuilder`** is a value, as a Str is: `append` gives a new builder and
the old one still reads as it did. Every version shares one Buffer and is a
length of it; an append to the newest version adds in place (Roc's in-place
append to a uniquely held Str), and an append to an older one copies that
version's bytes first. So a builder used linearly costs O(its text) in all,
and any other use costs a copy, never a wrong answer.

## Conversions for hand-owned code

Not Roc builtins either: what code past its cutover (front_end/) needs to
leave the library's types for OCaml's, each named with its user.

| Function | What it gives | Used by |
|---|---|---|
| `Rlist.to_array` | the items as an array, in order | test/test_roc.ml only (since the lexer returns an OCaml list, `Parser_basics.start` uses `Array.of_list`) |

## The VM's values and compiler (V1, V2)

What js/roc's Heap, Inspect, ValueRules and Compile call besides the rows
above (docs/VM.md, lane 2). "Roc" is read at the box's Roc checkout.

| Builtin | Roc meaning | Use |
|---|---|---|
| `List.update` | the item at an index replaced by a function of it, `Err(OutOfBounds)` past the end (`Rlist.update_error`) | Heap.roc, Compile.roc |
| `List.find_first_index` | the first accepted item's index, `Err(NotFound)` (`Rlist.find_first_index_error = No_match`, port/names.txt) | Heap.roc, Compile.roc |
| `List.fold` | the state through every item, first to last | Inspect.roc |
| `List.map_with_index` | the function of each item and its index | ValueRules.roc |
| `List.join_map` | the lists the function gives, joined | Compile.roc |
| `List.keep_oks` | the Ok values the function gives; its function's local Try of one bare tag is an option here (Checked_type.is_local_optional_result), so `Rlist.keep_oks` takes an option, and any other is a build error | Compile.roc |
| `List.sum` | the items added with their own type's checked plus, from its zero (`Rlist.sum ~plus ~zero`; translate.ml's summed_items: U8, U32, U64, I64, F64; any other item type is refused) | Compile.roc |
| `List.from_iter`, `U64.until` | a range's numbers, `a` up to but not `b`, as a list (an iterator is an OCaml `Seq.t`) | Compile.roc |
| `Dict.map`, `Dict.remove` | each value mapped with its key; the key's entry gone, unchanged when absent | Heap.roc |
| `Str.repeat` | `n` copies | Inspect.roc |
| `U64.times`, `U64.max`, `U64.to_f64` | checked (past 63 bits refused); the larger; the nearest double | Inspect.roc, ValueRules.roc |
| `U32.to_f64`, `U8.to_u64` | exact | ValueRules.roc, Inspect.roc |
| `I64.to_u32_wrap` | the low 32 bits | ValueRules.roc |
| `F64.minus`, `F64.max`, `F64.sqrt`, `F64.pow`, `F64.rem_by` | IEEE; max is `if a > b then a else b` (a NaN gives the second); sqrt of a negative crashes; pow Roc's own (below); rem_by the dividend's sign (fmod) | Inspect.roc, ValueRules.roc |
| `F64.sin`, `F64.cos`, `F64.tan`, `F64.atan`, `F64.pow` | Roc's own binary64 algorithms (src/builtins/float_math/: fdlibm's pow and atan, musl's sin, cos, tan and their argument reduction), ported exactly in roc_builtins/float_math.ml; the C library's differ in the last bit on some inputs, and pow(-1, y) for a huge even y is infinity, Roc's answer, where JavaScript's is 1 (docs/VM.md, lane 3) | BuiltinRules.roc, Canvas.roc, ValueRules.roc (`power`) |
| `F64.abs` | the sign bit cleared (-0 is 0) | BuiltinRules.roc |
| `F64.to_f32_wrap`, `F32.to_f64` | the nearest single, ties to even, infinity past its range; exact back (Math.fround) | BuiltinRules.roc |
| `List.count_if`, `List.with_capacity` | how many items the predicate accepts; an empty list (the room is nothing to a persistent vector) | Collector.roc, Machine.roc |
| `Str.ends_with`, `Str.with_ascii_uppercased`, `_lowercased` | the bytes' suffix (an empty one always); ASCII letters' case changed, every other byte kept | StringRules.roc |
| `Try.is_ok` | whether it is an Ok (roc_builtins/rtry.ml) | CollectionRules.roc |
| `F64.to_u8_try` | truncated toward zero; `Err(OutOfRange)` for NaN, the infinities and outside 0 to 255 | BuiltinRules.roc (`String.fromCharCode`) |
| `F32` methods (`to_f64`) | an F32's method dispatches to roc_builtins/f32.ml (translate.ml's library_module) | BuiltinRules.roc (Math.fround) |
| `F64.floor_to_i64_try`, `F64.floor_to_u64_try` | the floor, then `to_i64_try` / `to_u64_try`: `Err(OutOfRange)` for NaN, the infinities and outside the type; from 2^62 out the port crashes past 63 bits | ValueRules.roc, Inspect.roc |
| `List.replace` | the list with the item at an index replaced, and the item it held: `Ok({ list, prev })`, `Err(OutOfBounds)` at or past the end (`Rlist.replace`, a `{ list; prev }` record). Roc takes the item out of a list it holds uniquely, so `prev` can grow in place; the persistent list here is `List.set` and a read, so nothing is taken out and `prev` is shared (the `quadratic-string-build` marker, lane 6) | Instructions.roc (`template_joined`, `local_appended`, V5) |
| `U64.from_str` | an optional `+`, decimal digits with `_` only between two; `-` only before a zero (`-0` is 0); Err past 2^64 - 1 and for the malformed, as the pinned Roc answers (test/test_roc.ml, from a probe app). Roc's exponent and radix forms (`1e2` is 100, `0x10` 16) are refused (Crash.unsupported), as I64.from_str's are, and 2^62 to 2^64 - 1 past 63 bits | js/roc/JsCanvas.roc (frames, click frames; commands/vm_commands.ml) |
| `I64.to_f64` | the nearest double (OCaml's `float_of_int`): exact to 2^53, ties to even past it. A whole-number Dec's `to_f64` is written as I64's (translate.ml's dec_methods), the Dec's value being its integer | Vm.roc (`array_from!`'s index counter, V5) |

## Try: `Roc.Rtry`

A Roc `Try` is OCaml's `result` (docs/PLAN.md); its methods are here.

| Builtin | Roc meaning | Use | Roc |
|---|---|---|---|
| `Try.map_err` | the Err's value mapped; an Ok as it is | js/roc/ValueRules.roc:403, :581 | `map_err` |

## Box: `Roc.Rbox`

| Builtin | Roc meaning | Use | Roc |
|---|---|---|---|
| `Box.box` | the value behind one indirection | Parser.roc:91 | :5837 |
| `Box.unbox` | the value back | ScopeLayout.roc:32, Resolve.roc:154 | :5840 |

## Tuples: `Roc.Rtuple`

Roc's `==` on a tuple compares item by item, each item by its own type's
equality; the tuple is equal when every item is. A derived equality
(transpiler/equality.ml) of a type holding a tuple passes each item's
equality, as it passes `Rlist.equal` its items'.

| Builtin | Roc meaning | Use | Roc |
|---|---|---|---|
| `==` on `(a, b)` | `Rtuple.equal2 ~eq1 ~eq2`: both items equal | KavaTypes.roc:34 (`Record(List((Str, KavaTypes.Shape)))`) | structural equality, the checker's |

## Builtins that never raise: the transpiler's allow-list

`transpiler/totality.ml` counts a call of one of these as raising nothing when
its operands raise nothing, so no `evaluated_N` let is needed to keep Roc's
order of evaluation (totality.ml's header). "Calls" names the arguments
that are functions it calls (the receiver is 0); such an argument must be a
lambda whose body raises nothing, or a total function of the run. A test
holds this table and totality.ml's `total_builtins` in step.

Off the list on purpose: every number operation (`plus` and the other
checked ones crash past their range), and the lookups (`get`, `first`,
`last`, `sublist`, `drop_first`, `split_first`, `from_utf8`), kept off out
of caution even where the library gives a result rather than a crash.

| Builtin | Calls | Why it never raises |
|---|---|---|
| `List.len` | | a stored count |
| `List.is_empty` | | a stored count compared |
| `List.append` | | a persistent vector's push: no bound to break |
| `List.concat` | | appends each item |
| `List.map` | 1 | total iff its function is |
| `List.any` | 1 | total iff its predicate is |
| `List.drop_if` | 1 | total iff its predicate is |
| `List.find_first` | 1 | total iff its predicate is; absence is a result |
| `Str.concat` | | OCaml's `^` |
| `Str.starts_with` | | a prefix compare |
| `Str.join_with` | | a Buffer of the parts |
| `Str.count_utf8_bytes` | | String.length |
| `Str.is_empty` | | a string compare |
| `Dict.empty` | | a constant |
| `Dict.insert` | | an AVL insert, ordered by compare |
| `Dict.contains` | | an AVL lookup, ordered by compare |
| `Set.empty` | | a constant |
| `Set.insert` | | Set.add |
| `Set.contains` | | Set.mem |
| `Box.box` | | nothing in OCaml: the value itself |
| `Box.unbox` | | nothing in OCaml: the value itself |
