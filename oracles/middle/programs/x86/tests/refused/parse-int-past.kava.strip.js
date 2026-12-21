// stops: x86: `parse_int` of digits whose value passes 2^53 is not compiled yet
// A run of digits past 2^53, which node rounds, stops; 2^53 itself is read.
console.log(`${parseInt("9007199254740992", 10)}`);
console.log(`${parseInt("9007199254740993", 10)}`);
