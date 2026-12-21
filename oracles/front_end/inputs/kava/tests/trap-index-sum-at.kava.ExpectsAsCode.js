// An item read at a sum equal to the length traps with the read's message:
// the sum is in range, so its own test passes on the read's cold way
// (x86/roc/TypedLowering.roc, `moved_tests_items`).
function at(cells           , i     , j     )      {
  let count      = 0;
  if (cells[i + j]) ++count;
  return count;
}
print_line(`${at([true, true, false], 1, 1)}`);
print_line(`${at([true, true, false], 2, 1)}`);
