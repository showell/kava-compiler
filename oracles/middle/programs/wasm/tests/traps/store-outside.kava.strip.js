// trap: kava: item stored outside the array: `[]` (store-outside.kava, line 6, column 5)
// An item store outside its array traps (LANGUAGE.md 2.6, R1): the near
// misses overwrite an item inside the array and append at exactly its
// length, then a store one past the length stops the program.
function put(xs, i, v) {
  xs[i] = v;
  return xs.length;
}
const xs = [4, 5];
console.log(`${put(xs, 0, 7)}`);
console.log(`${put(xs, 2, 8)}`);
console.log(`${put(xs, 4, 9)}`);
