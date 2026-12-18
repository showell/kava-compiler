// holds: a string's length in UTF-16 code units, as JavaScript counts
// it, for non-ASCII text: an en dash, accented and CJK characters (one unit
// each, 2 or 3 UTF-8 bytes), characters past U+FFFF (two units each, 4
// bytes), a combining mark (its own unit), escapes; lengths of texts built
// by appends in a loop, by `+`, by a template and by String; the parts of
// a split; and a loop bounded by a non-ASCII text's length.
console.log("2–1".length, "é".length, "naïve café".length, "日本語".length, "".length);
console.log("😀".length, "a😀b".length, "𝄞𝄞".length, "é".length, "é–".length);
let built = "";
const lengths = [];
for (let i = 0; i < 5; i++) {
  built += i % 2 === 0 ? "–" : "😀";
  lengths.push(built.length);
}
console.log(lengths.join(","), built.length);
const joined = "ab" + "–" + "😀" + "c";
const slot = `${joined}|${"日本"}`;
console.log(joined.length, slot.length, String("ü").length + 1);
console.log("a–b c😀 日本語".split(" ").map(w => w.length).join(" "));
let steps = 0;
const text = "π≈3.14 😀";
for (let i = 0; i < text.length; i++) steps++;
console.log(steps, text.length === 9);
