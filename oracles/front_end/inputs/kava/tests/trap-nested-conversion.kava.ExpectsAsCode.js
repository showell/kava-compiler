// One trap: `toI32` of a checked sum, `a + b`, traps at the conversion's
// own place when the sum leaves the i32's range, its message naming the
// value; the sum's labels stay the sum's. The near miss before it fits.
function narrowed(a     , b     )      {
  return to_i32(a + b);
}
print_line(`${narrowed(2147483646, 1)}`);
print_line(`${narrowed(2147483647, 1)}`);
