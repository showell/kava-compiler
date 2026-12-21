// A chain of sums a length compare ends, squares' corner block, whose
// range tests move to the compare's cold way (x86/roc/TypedLowering.roc,
// `chain_moved`): the sums that pass and both ways of the compare
// (trap-corner-negative.kava holds a negative sum).
function corner(cells           , width     , row     , left     , side     )      {
  const bottom_left      = (row + side) * width + left;
  const bottom_right      = bottom_left + side;
  if (bottom_right < cells.length && cells[bottom_left] && cells[bottom_right]) return 1;
  return 0;
}
function below(xs           , n     , w     , a     , b     )      {
  const s      = n * w + a;
  const t      = s + b;
  if (t < xs.length) return t;
  return -1;
}
function squares(cells           , width     )      {
  let count      = 0;
  for (let i      = 0; i < cells.length; ++i) {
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
const map            = [true, true, true, true, true, true, true, true, true];
print_line(`${corner(map, 3, 0, 0, 1)}`);
print_line(`${corner(map, 3, 1, 1, 1)}`);
print_line(`${corner(map, 3, 1, 0, 2)}`);
print_line(`${below(map, 2, 3, 2, 1)}`);
print_line(`${below(map, 0, 3, 0, 0)}`);
print_line(`${below(map, 3, 3, 0, 0)}`);
print_line(`${squares(map, 3)}`);
print_line(`${squares([true, true, true, true, true, true], 3)}`);
