// `(-2) ** 33` overflows an i32 below, after `(-2) ** 31`, -2^31 itself,
// fit: checked mode traps there.
function powI32(b     , e     )      {
	return b ** e;
}
console.log(powI32(-2, 31));
console.log(powI32(-2, 33));
