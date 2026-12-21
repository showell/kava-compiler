// A frame store sunk past a trap (x86/roc/Sinking.roc): `side` is read only
// where the cell at `right` is a tree, and the other way adds to an i64 that
// traps on overflow, a jump to a stop that reads no frame, so the store and
// its chain still sink onto the tree's way. The full maps add nothing; the
// last map's empty cells overflow `count`, and the program ends with checked
// mode's trap.
// x86/remarks.shale holds its `sinking` remark, the sink's proof.
function count_squares(cells           , width     , step     )      {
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
        } else { count = count + step; }
      }
    }
  }
  return count;
}

const step      = 4000000000000000;
print_line(`${count_squares([true, true, true, true, true, true, true, true, true], 3, step)}`);
print_line(`${count_squares([true, true, true, true, true, true], 3, step)}`);
print_line(`${count_squares([true, false, false, false, false, false, false, false, false, false, false, false], 12, step)}`);
