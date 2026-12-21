// A string's `charCodeAt` over ASCII and 2-, 3- and 4-byte characters:
// 😀, past U+FFFF, answers its two surrogates, one at each of its units,
// each an i32 code unit; an index at the end or before the start stops
// (wasm/tests/string-queries-stop-char-code-at.kava).
const t         = "aé€😀z";
print_line(`${t.charCodeAt(0)} ${t.charCodeAt(1)} ${t.charCodeAt(2)} ${t.charCodeAt(3)} ${t.charCodeAt(4)} ${t.charCodeAt(5)}`);
print_line(`${t.charCodeAt(t.length - 1)} ${"abc".charCodeAt(2)} ${"abc".charCodeAt(0) + 1}`);
