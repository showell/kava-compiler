// trap: kava: `Number` of text other than a sign and up to 15 digits is not compiled yet
// arguments: 1.5
// `Number` of a fraction's text, which js-to-wasm reads no further than a
// sign and 15 digits, stops rather than guess.
const args = process.argv;
console.log(`${Number(args[2])}`);
