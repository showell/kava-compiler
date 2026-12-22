// A substitution's stop names the line of its own `${`, not the template's.
console.log("before");
const o = { toString: 5 };
const s = `a
b ${1}
c ${o}`;
console.log(s);
