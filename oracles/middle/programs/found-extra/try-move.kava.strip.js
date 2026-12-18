// A move in a `try`, and `s` given a new value in its `catch`.
function f(s) {
  let t = "";
  try {
    t = s;
  } catch (e) {
    s = "c";
  }
  return t;
}
console.log(`${f("a")}`);
