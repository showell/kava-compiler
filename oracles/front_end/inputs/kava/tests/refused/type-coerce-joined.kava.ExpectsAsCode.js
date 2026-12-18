// refused: type: `grid.join(";")` is joined, which converts each item to text, but its items are arrays: join each row in a loop, then join the rows' texts (line 3, column 19)
function f(grid            )         {
  return grid.join(";");
}
print_line(`${f([[1, 2], [3]])}`);
