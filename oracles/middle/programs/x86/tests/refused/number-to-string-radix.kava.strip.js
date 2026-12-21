// stops: x86: a number's `to_string` in a radix that is no whole number from 2 to 36 is not compiled yet
// A radix past 36, which node throws a RangeError for, stops: the digits in
// radix 16 print first.
const n = 255;
const radix = 37;
console.log(n.toString(16));
console.log(n.toString(radix));
