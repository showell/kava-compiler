// A closure's capture of an owned string spends it but is no move; a `const u = t` beside it is one.
function f() {
  let s = "a";
  const g = () => s.length;
  let t = "b";
  const u = t;
  return g() + u.length;
}
console.log(`${f()}`);
