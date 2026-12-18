// trap: kava: item stored outside the array: `[]` (store-key-read.kava, line 4, column 3)
const xs = [1];
const ys = [4];
xs[ys[0]] = 5;
console.log(`${xs.length}`);
