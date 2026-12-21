// `s += x` on a local (the text value's T4: Instructions.local_appended
// appends in place to the newest value).
let s = "";
for (let i = 0; i < __N__; ++i) { s += "x"; }
console.log(s.length);
