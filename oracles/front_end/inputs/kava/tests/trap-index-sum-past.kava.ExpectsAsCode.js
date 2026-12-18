// An item read at a sum past 2^53 - 1 traps with the sum's message, not
// the read's: the read's cold way tests the sum's range first, as checked
// mode's sum trap fires before its read.
function at(cells           , i     , j     )      {
  let count      = 0;
  if (cells[i + j]) count++;
  return count;
}
print_line(`${at([true, true, false], 2, 0)}`);
print_line(`${at([true, true, false], 9007199254740991, 1)}`);
