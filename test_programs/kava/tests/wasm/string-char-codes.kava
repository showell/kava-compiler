// A string's `charCodeAt` over ASCII and 2-, 3- and 4-byte characters:
// 😀, past U+FFFF, answers its two surrogates, one at each of its units,
// each an i32 code unit; an index at the end or before the start stops
// (wasm/tests/string-queries-stop-char-code-at.kava).
const t: string = "aé€😀z";
print_line(`${t.char_code_at(0)} ${t.char_code_at(1)} ${t.char_code_at(2)} ${t.char_code_at(3)} ${t.char_code_at(4)} ${t.char_code_at(5)}`);
print_line(`${t.char_code_at(t.length - 1)} ${"abc".char_code_at(2)} ${"abc".char_code_at(0) + 1}`);
