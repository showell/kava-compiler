// refused: not compiled yet: a value returned from a function with no result type (line 2, column 1)
function f() {
  return K;
}
const K = 1;
console.log(`${f()}`);
