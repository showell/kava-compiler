// A negative exponent traps for any base but 1 and -1, as Roc's `pow`
// crashes: `2 ** -1` would be a fraction.
function powI32(b: i32, e: i32): i32 {
	return b ** e;
}
print_line(`${powI32(-1, -1)}`);
print_line(`${powI32(2, -1)}`);
