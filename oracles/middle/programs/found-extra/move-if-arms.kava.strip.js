// A move in each arm of an `if`: `return s` in one, `const t = s` in the other.
function pick(s, flag) {
  if (flag) {
    return s;
  } else {
    const t = s;
    return t;
  }
}
console.log(`${pick("a", true)} ${pick("b", false)}`);
