// Moves in two `switch` cases, and an append in one.
function f(s, k) {
  switch (k) {
    case 1:
      return s;
    default:
      s += "?";
      return s;
  }
}
console.log(`${f("a", 1)} ${f("b", 2)}`);
