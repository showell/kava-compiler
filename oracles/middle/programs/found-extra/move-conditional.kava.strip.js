// A move through `?:`'s arm, `const t = flag ? s : "none"`.
function f(s, flag) {
  const t = flag ? s : "none";
  return t;
}
console.log(`${f("a", true)}`);
