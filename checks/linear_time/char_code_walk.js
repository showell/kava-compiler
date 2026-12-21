// The audit's strindex shape: charCodeAt at every byte of a text (the text
// value's T3: the method reads one byte, with no copy of the text).
const s = "ab".repeat(__N__ / 2);
let t = 0;
for (let i = 0; i < s.length; ++i) { t += s.charCodeAt(i); }
console.log(t);
