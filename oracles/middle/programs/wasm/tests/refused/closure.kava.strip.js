// refused: not compiled yet: a value returned from a function with no result type (line 3, column 1)
let count = 0;
function bump() {
  count += 1;
  return count;
}
console.log(`${bump()}`);
