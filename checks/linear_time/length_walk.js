// A loop bounded by a text's .length, read every pass (the text value's
// T3: the length and the ASCII flag are fields, not a scan).
const s = "ab".repeat(__N__ / 2);
let n = 0;
for (let i = 0; i < s.length; i++) { n++; }
console.log(n);
