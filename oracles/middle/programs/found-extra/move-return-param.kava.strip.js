// An owned parameter appended by `s = s + e` and moved by `return s`.
function give(s) {
  s = s + "!";
  return s;
}
console.log(`${give("a")}`);
