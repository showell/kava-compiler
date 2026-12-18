// trap: kava: item stored outside the array: `[]` (store-literal.kava, line 3, column 3)
const xs = [1];
xs[3] = 5;
console.log(`${xs.length}`);
