// refused: not compiled yet: a value that is not a number, an integer, a boolean, a string, an array, an object, a Map or a Set (line 2, column 5)
let count = 0;
function bump() {
  count += 1;
  return count;
}
console.log(`${bump()}`);
