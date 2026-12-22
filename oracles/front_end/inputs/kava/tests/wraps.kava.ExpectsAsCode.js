// `wrapI32` wraps as JavaScript's ToInt32 does, never trapping, and
// `divFloor` divides integers rounding toward negative infinity, beside
// `divTrunc`, trapping on a zero divisor. The campfire port's hash and the
// raster port's FNV (canvas/campfire/FRICTION.md) wrote both by hand.
function mix(h     , c     )      {
  return to_i32_wrapped(to_number(h) * 31 + to_number(c));
}

function cell(x     , size     )      {
  return div_floor(x, size);
}

function longCell(x     , size     )      {
  return div_floor(x, size);
}

let h      = 7;
for (let i      = 0; i < 20; ++i) h = mix(h, i);
print_line(`${h} ${to_i32_wrapped(4294967296 + 5)} ${to_i32_wrapped(2147483648)} ${to_i32_wrapped(-1.5)}`);
const minusSeven      = -7;
print_line(`${cell(-7, 2)} ${cell(7, 2)} ${div_trunc(minusSeven, 2)} ${longCell(-9007199254740991, 2)}`);
print_line(`${cell(7, 0)}`);
