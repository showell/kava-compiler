// `s += x` on a variable a closure captures (a boxed slot: `binary`'s Add).
let s = "";
const add = (x) => { s += x; };
for (let i = 0; i < __N__; i++) { add("x"); }
console.log(s.length);
