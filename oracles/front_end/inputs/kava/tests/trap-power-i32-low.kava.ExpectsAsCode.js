// `(-2) ** 33` overflows an i32 below, after `(-2) ** 31`, -2^31 itself,
// fit: checked mode traps there.
function powI32(b     , e     )      {
	return b ** e;
}
print_line(`${powI32(-2, 31)}`);
print_line(`${powI32(-2, 33)}`);
