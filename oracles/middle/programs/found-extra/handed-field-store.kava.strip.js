// move-field-store's near miss: `o.k = own s` is written, so it is no move; the append stays.
let s = "ab";
s += "c";
const o = { k: "" };
o.k = s;
console.log(`${o.k}`);
