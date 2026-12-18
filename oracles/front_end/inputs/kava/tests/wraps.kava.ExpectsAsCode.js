// `wrapI32` wraps as JavaScript's ToInt32 does, never trapping, and
// `divFloor` divides integers rounding toward negative infinity, beside
// `divTrunc`, trapping on a zero divisor. The campfire port's hash and the
// raster port's FNV (canvas/campfire/FRICTION.md) wrote both by hand.
function mix(h     , c     )      {
  return wrapI32(toNumber(h) * 31 + toNumber(c));
}

function cell(x     , size     )      {
  return divFloor(x, size);
}

function longCell(x     , size     )      {
  return divFloor(x, size);
}

let h      = 7;
for (let i      = 0; i < 20; i++) h = mix(h, i);
print_line(`${h} ${wrapI32(4294967296 + 5)} ${wrapI32(2147483648)} ${wrapI32(-1.5)}`);
const minusSeven      = -7;
print_line(`${cell(-7, 2)} ${cell(7, 2)} ${divTrunc(minusSeven, 2)} ${longCell(-9007199254740991, 2)}`);
print_line(`${cell(7, 0)}`);
