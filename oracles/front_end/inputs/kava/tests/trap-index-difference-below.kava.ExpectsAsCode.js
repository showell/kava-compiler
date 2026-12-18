// An item read at a difference below -(2^53 - 1) traps with the
// difference's message, not the read's.
function at(cells           , i     , j     )      {
  let count      = 0;
  if (cells[i - j]) count++;
  return count;
}
print_line(`${at([true, true, false], 2, 1)}`);
print_line(`${at([true, true, false], -9007199254740991, 1)}`);
