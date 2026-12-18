// refused: not compiled yet: an array written with no typed place (line 4, column 11)
// An array of numbers given a string would hold two kinds of items, which
// no static kind of its items says.
const a = [1, 2];
a.push("three");
console.log(`${a.length}`);
