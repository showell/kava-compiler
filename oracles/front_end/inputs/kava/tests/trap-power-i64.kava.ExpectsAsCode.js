// `2 ** 53` is past an i64's checked range under node, 2^53 - 1, after
// `2 ** 52` fit: checked mode traps there.
function powI64(b: i64, e: i64): i64 {
	return b ** e;
}
print_line(`${powI64(2, 52)}`);
print_line(`${powI64(2, 53)}`);
