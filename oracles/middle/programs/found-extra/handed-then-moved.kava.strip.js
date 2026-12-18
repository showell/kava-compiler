// `keep(own s)` hands `s` over (no move); given a new value, it is then moved by `const u = s`.
function keep(t) {
  return t.length;
}
let s = "a";
console.log(`${keep(s)}`);
s = "b";
const u = s;
console.log(`${u}`);
