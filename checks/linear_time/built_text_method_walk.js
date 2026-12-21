// A text built by appends, then walked by charCodeAt (the text value's T5:
// a method on a stored text reads it in place, never copying it whole).
let s = "";
for (let i = 0; i < __N__; ++i) { s += "ab"; }
let t = 0;
for (let i = 0; i < s.length; ++i) { t += s.charCodeAt(i); }
console.log(t);
