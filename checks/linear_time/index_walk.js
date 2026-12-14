// A walk of a text by s[i], comparing each character with === (the text
// value's T3: s[i] is one shared one-byte text, === compares bytes).
const s = "ab".repeat(__N__ / 2);
let t = 0;
for (let i = 0; i < s.length; i++) { t += s[i] === "a" ? 1 : 0; }
console.log(t);
