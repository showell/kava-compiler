// A walk of a text by s[i], comparing each character with === (the text
// value's T3: s[i] is one shared one-byte text, === compares bytes). The
// text is built by appends, so the walk reads a stored text, not a literal.
let s = "";
for (let i = 0; i < __N__ / 2; i++) { s += "ab"; }
let t = 0;
for (let i = 0; i < s.length; i++) { t += s[i] === "a" ? 1 : 0; }
console.log(t);
