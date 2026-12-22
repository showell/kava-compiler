// The `ensures` twin of contract-offsets-overflow-requires.kava: the
// offsets' difference passes I64, which once crashed kava, and now leaves the
// clause not proved (kava/tests/contract-offsets-large.kava is the near miss).
function h(w: i64): i64 ensures result + 3000000000 * 3000000000 <= result - 3000000000 * 3000000000 {
  return w;
}
print_line(`${h(1)}`);
