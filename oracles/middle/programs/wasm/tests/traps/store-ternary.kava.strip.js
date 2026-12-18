// trap: kava: item stored outside the array: `[]` (store-ternary.kava, line 4, column 24)
function g(c) {
  const xs = [1];
  c ? (xs[1] = 2) : (xs[5] = 3);
  return xs.length;
}
console.log(`${g(false)}`);
