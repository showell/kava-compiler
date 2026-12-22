// stops: x86: `string_from_char_code` of a code past ASCII is not compiled yet
// A code past 2^63 is taken modulo 2^16 (node's 2048 here), past ASCII, so
// it stops; x86 once read every code past 2^63 as 0 and printed it.
const odd = String.fromCharCode(Infinity) + String.fromCharCode(NaN) + String.fromCharCode(-Infinity) + String.fromCharCode(1e300) + String.fromCharCode(65.9) + String.fromCharCode(65601) + String.fromCharCode(9007199254740992);
for (let i = 0; i < odd.length; ++i) console.log(`${i} ${odd.charCodeAt(i)}`);
console.log(`${String.fromCharCode(9223372036854777856).charCodeAt(0)}`);
