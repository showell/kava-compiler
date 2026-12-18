// An item read at a negative sum traps with the read's message: a negative
// index is past every length, and the sum is in range.
function at(cells           , i     , j     )      {
  let count      = 0;
  if (cells[i + j]) count++;
  return count;
}
print_line(`${at([true, true, false], 1, -1)}`);
print_line(`${at([true, true, false], 1, -2)}`);
