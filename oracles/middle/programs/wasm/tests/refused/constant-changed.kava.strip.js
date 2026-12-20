// refused: not compiled yet: a value returned from a function with no result type (line 3, column 1)
let n = 1;
function f() {
  return n;
}
console.log(`${f()}`);
n = 2;
console.log(`${f()}`);
