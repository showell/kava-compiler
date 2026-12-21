// An item read of a typed array whose length a pop in the same loop cut:
// the read tests the length as it is, not as it was when the loop began.
function shrink(cells           , n     )      {
  let count      = 0;
  for (let i      = 0; i < n; ++i) {
    if (cells[i]) ++count;
    cells.pop();
  }
  return count;
}
print_line(`${shrink([true, true, true, true], 2)}`);
print_line(`${shrink([true, true, true, true], 3)}`);
