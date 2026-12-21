// holds: positional reads on texts that share a store's bytes and its
// UTF-16 index: a longer value read first and its prefix after, the
// prefix read first and the longer after, a branch off an older value
// (a copy), and a loop that appends and reads the newest unit each turn.
const a = "é";
const b = a + "😀x";
const c = b + "ü–";
console.log(c.charCodeAt(5), c.indexOf("–"), b.charCodeAt(2), b.indexOf("x"), b.slice(1));
const d = b + "日";
console.log(d.charCodeAt(4), d.indexOf("日"), c.lastIndexOf("ü"), b.length, c.length, d.length);
const e = c + "😀";
console.log(e.charCodeAt(7), e.charCodeAt(6), c.at(-1), e.indexOf("😀", 2));
let s = "";
const seen = [];
for (let i = 0; i < 9; ++i) {
  s += i % 3 === 0 ? "😀" : i % 3 === 1 ? "é" : "z";
  seen.push(s.charCodeAt(s.length - 1), s.indexOf("é", s.length - 2));
}
console.log(seen.join(","));
