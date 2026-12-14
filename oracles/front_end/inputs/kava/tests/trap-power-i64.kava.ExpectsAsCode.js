// `2 ** 53` is past an i64's checked range under node, 2^53 - 1, after
// `2 ** 52` fit: checked mode traps there.
function powI64(b     , e     )      {
	return b ** e;
}
console.log(powI64(2, 52));
console.log(powI64(2, 53));
