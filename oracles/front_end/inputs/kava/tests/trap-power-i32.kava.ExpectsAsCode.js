// `2 ** 31` overflows an i32 at its last product, after `2 ** 30` fit
// (kava/tests/integer-power.kava): checked mode traps there.
function powI32(b     , e     )      {
	return b ** e;
}
print_line(`${powI32(2, 30)}`);
print_line(`${powI32(2, 31)}`);
