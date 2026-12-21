// `wrapI32` wraps as JavaScript's ToInt32 does, never trapping, and
// `divFloor` divides integers rounding toward negative infinity, beside
// `divTrunc`, trapping on a zero divisor. The campfire port's hash and the
// raster port's FNV (canvas/campfire/FRICTION.md) wrote both by hand.
function mix(h, c) {
  return (((h) * 31 + (c)) | 0);
}

function cell(x, size) {
  return Math.floor((x) / ( size));
}

function longCell(x, size) {
  return Math.floor((x) / ( size));
}

let h = 7;
for (let i = 0; i < 20; ++i) h = mix(h, i);
console.log(`${h} ${((4294967296 + 5) | 0)} ${((2147483648) | 0)} ${((-1.5) | 0)}`);
const minusSeven = -7;
console.log(`${cell(-7, 2)} ${cell(7, 2)} ${Math.trunc((minusSeven) / ( 2))} ${longCell(-9007199254740991, 2)}`);
console.log(`${cell(7, 0)}`);
