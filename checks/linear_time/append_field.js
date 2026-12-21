// `o.s += x` on an object's field (a property load, Add, store).
const o = { s: "" };
for (let i = 0; i < __N__; ++i) { o.s += "x"; }
console.log(o.s.length);
