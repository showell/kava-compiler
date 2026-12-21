// An item read of a typed array at an index a call gives: in range, then
// the length, which stops the program.
function at_end(cells           , back     )      {
  return cells.length - back;
}
function count_from(cells           , back     )      {
  let count      = 0;
  for (let i      = 0; i < 2; ++i) {
    if (cells[at_end(cells, back)]) ++count;
  }
  return count;
}
print_line(`${count_from([false, true], 1)}`);
print_line(`${count_from([false, true], 0)}`);
