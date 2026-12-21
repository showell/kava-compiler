// A frame store sunk (x86/roc/Sinking.roc): the squares count's inner loop
// computes `side` on every step but reads it only where the cell at `right`
// is a tree, so js-x86 moves the store, with the instructions that compute
// it, past the bounds test's jump and the cell's test onto that way.
// x86/remarks.shale holds its `sinking` remark, the sink's proof.
function count_squares(cells           , width     )      {
  let count      = 0;
  const cell_count      = cells.length;
  for (let i      = 0; i < cell_count; ++i) {
    if (cells[i]) {
      const row      = div_trunc(i, width);
      const left      = i % width;
      for (let right      = left + 1; right < width; ++right) {
        const side      = right - left;
        if (cells[row * width + right]) {
          const bottom_left      = (row + side) * width + left;
          const bottom_right      = bottom_left + side;
          if (bottom_right < cells.length && cells[bottom_left] && cells[bottom_right]) ++count;
        }
      }
    }
  }
  return count;
}

print_line(`${count_squares([true, true, true, true, true, true, true, true, true], 3)}`);
print_line(`${count_squares([true, false, true, true, true, true, true, true, true], 3)}`);
print_line(`${count_squares([true, true, true, true, true, true], 3)}`);
