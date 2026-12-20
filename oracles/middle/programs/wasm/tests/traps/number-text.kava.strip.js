// trap: kava: `Number` of text past its exact reader is not compiled yet
// arguments: 1.5e30
// `Number` of a text whose power of ten is past 22, which the exact reader
// leaves, stops rather than guess.
const args = process.argv;
console.log(`${Number(args[2])}`);
