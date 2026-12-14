// A string local typed where it is declared: its `indexOf` is an i64, and
// `slice` takes it. The near miss of refused/string-local-index.kava.
const SIZE      = 2;
let text         = "";
for (let i      = 0; i < SIZE; i++) text += "a. b ";
console.log(text.slice(0, text.indexOf(".") + 1));
