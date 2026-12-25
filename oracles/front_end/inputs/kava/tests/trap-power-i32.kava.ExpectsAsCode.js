// `2 ** 31` overflows an i32 at its last product, after `2 ** 30` fit
// (kava/tests/integer-power.kava): checked mode traps there.
function powI32(b: i32, e: i32): i32 {
	return b ** e;
}
print_line(`${powI32(2, 30)}`);
print_line(`${powI32(2, 31)}`);
