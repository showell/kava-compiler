// Appends and positional reads in one loop, on non-ASCII text: each turn
// appends to the text, then reads its newest unit by charCodeAt. The
// store's UTF-16 index is extended over the new bytes alone, never built
// again from the start a turn.
let s = "";
let t = 0;
for (let i = 0; i < __N__; ++i) {
  s += i % 3 === 0 ? "😀" : "é";
  t += s.charCodeAt(s.length - 1);
}
console.log(t);
