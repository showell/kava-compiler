// holds: positional reads on non-ASCII text, in UTF-16 units as
// JavaScript counts them: charCodeAt (each half of a character past U+FFFF
// its own surrogate), indexing, charAt and at, slice and substring (cuts on
// either side of a pair, negative and clamped ends), indexOf, includes and
// lastIndexOf (their answers and their starts in units), trim, trimStart
// and trimEnd of JavaScript's white space, and split into characters of
// text with none past U+FFFF; and the font shape, a text's codes read in a
// loop bounded by its length.
const s = "a–é😀b日";
const codes = [];
for (let i = 0; i < s.length; ++i) codes.push(s.charCodeAt(i));
console.log(s.length, codes.join(","));
console.log(s.charCodeAt(-1), s.charCodeAt(7), s.charCodeAt(1.9), s.charCodeAt());
console.log(s[0], s[1], s[2], s[5], s[6], s[7], s.charAt(1), s.charAt(9) === "", s.at(-1), s.at(-2), s.at(9));
console.log(s.slice(1, 3), s.slice(3, 5), s.slice(2, 6), s.slice(-1), s.slice(-2, -1), s.slice(5, 2) === "", s.slice(5));
console.log(s.substring(5, 1), s.substring(-3, 2), s.substring(3, 99), s.substring(0));
console.log(s.indexOf("b"), s.indexOf("😀"), s.indexOf("日"), s.indexOf("é", 3), s.indexOf("z"), s.indexOf("b", 4), s.indexOf("b", 6));
console.log(s.includes("😀b"), s.includes("a", 1), s.lastIndexOf("日"), "é–é–".lastIndexOf("é"), "x😀y😀".lastIndexOf("😀"));
const padded = " 　 héllo \t";
console.log("[" + padded.trim() + "]", "[" + padded.trimStart() + "]", ("[" + padded.trimEnd() + "]").length);
console.log("é–ü".split("").join("|"), "日本".split("").length);
function font_codes(text) {
  const out = [];
  for (let i = 0; i < text.length; ++i) out.push(text.charCodeAt(i));
  return out;
}
console.log(font_codes("2–1 π😀").join(" "));
