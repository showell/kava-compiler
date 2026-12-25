// `own`, `lent` and `inout` are words only before a parameter: here each
// is a parameter's name.
function f(own, lent, inout) {
  return own + lent + inout;
}
console.log(f(1, 2, 3));
