// The methods of Math that are wasm instructions, at their edges, held to
// node (wasm/roc/Math.roc): rounding of ±0.5, -0, the infinities, NaN,
// numbers about 2^52 and 2^53 and huge ones; min and max with NaN and
// with -0 and +0 either way round; fround's rounding, ties to even.
const big         = 4503599627370496;
const huge         = 1e308;
const tiny         = 5e-324;
let zero         = 0;
let negative_zero         = -zero;
// Typed, the builtins `Infinity` and `NaN` have no known type, so a typed
// parameter takes them spelled as divisions.
const infinity         = 1 / 0;
const nan         = 0 / 0;
function rounded(x        )       {
  print_line(`${Math.floor(x)} ${Math.ceil(x)} ${Math.trunc(x)}`);
}
rounded(0.5);
rounded(-0.5);
rounded(1.5);
rounded(-1.5);
rounded(negative_zero);
rounded(zero);
rounded(infinity);
rounded(-infinity);
rounded(nan);
rounded(big - 0.5);
rounded(-big + 0.5);
rounded(big + 1);
rounded(big * 2 - 1);
rounded(big * 2 + 2);
rounded(huge);
rounded(-huge);
rounded(tiny);
rounded(-tiny);
rounded(0.9999999999999999);
rounded(-0.9999999999999999);
print_line(`${Math.min(zero, negative_zero)} ${Math.min(negative_zero, zero)}`);
print_line(`${Math.max(zero, negative_zero)} ${Math.max(negative_zero, zero)}`);
print_line(`${Math.min(NaN, 1)} ${Math.min(1, NaN)} ${Math.max(NaN, 1)} ${Math.max(1, NaN)}`);
print_line(`${Math.min(Math.min(3, NaN), 1)} ${Math.max(Math.max(-Infinity, 2), 7)}`);
print_line(`${Math.min(-Infinity, huge)}`);
print_line(`${Math.abs(negative_zero)} ${Math.abs(-Infinity)} ${Math.abs(NaN)} ${Math.abs(-tiny)}`);
print_line(`${Math.sqrt(negative_zero)} ${Math.sqrt(-1)} ${Math.sqrt(2)} ${Math.sqrt(Infinity)}`);
print_line(`${Math.fround(0.1)} ${Math.fround(1.5)} ${Math.fround(16777217)} ${Math.fround(16777219)}`);
print_line(`${Math.fround(3.4028235677973366e38)} ${Math.fround(1e39)} ${Math.fround(-1e39)}`);
print_line(`${Math.fround(negative_zero)} ${Math.fround(tiny)} ${Math.fround(NaN)} ${Math.fround(1.401298464324817e-45)}`);
print_line(`${Math.fround(2.1019476964872256e-45)} ${Math.fround(-huge)}`);
