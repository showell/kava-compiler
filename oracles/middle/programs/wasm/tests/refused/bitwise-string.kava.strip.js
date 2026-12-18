// refused: not compiled yet: a value that is not a number, an integer, a boolean, a string, an array, an object, a Map or a Set (line 5, column 7)
// A bitwise operator is compiled of numbers alone: a string's ToInt32 would
// read it as a number as the program runs. js-x86's front end refuses it
// first, and Lower.roc's `numbers` would refuse it too.
const s = "12";
console.log(`${s | 1}`);
