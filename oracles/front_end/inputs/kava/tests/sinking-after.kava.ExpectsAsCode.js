// A frame store sunk from a variable declared before its loop
// (x86/roc/Sinking.roc): `side` is assigned on every step of the inner loop
// but read only where the cell at `right` is a tree, and never after the
// loop, so its store and chain sink onto the tree's way as a `const` does.
// x86/remarks.shale holds its `sinking` remark, the sink's proof.
function count_squares(cells           , width     )      {
  let count      = 0;
  const cell_count      = cells.length;
  for (let i      = 0; i < cell_count; ++i) {
    if (cells[i]) {
      const row      = div_trunc(i, width);
      const left      = i % width;
      let side      = 0;
      for (let right      = left + 1; right < width; ++right) {
        side = right - left;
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
