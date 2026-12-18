// A move: an owned string, appended once, handed over by `const t = s`, a hand-over the reader didn't write.
let s = "ab";
s += "c";
const t = s;
console.log(`${t}`);
