// refused: not compiled yet: a value that is not a number, an integer, a boolean, a string, an array, an object, a Map or a Set (line 2, column 5)
let n = 1;
function f() {
  return n;
}
console.log(`${f()}`);
n = 2;
console.log(`${f()}`);
