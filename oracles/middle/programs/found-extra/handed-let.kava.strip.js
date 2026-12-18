// move-let's near miss: `const t = own s` is a hand-over the reader wrote, so it is no move; the append stays.
let s = "ab";
s += "c";
const t = s;
console.log(`${t}`);
