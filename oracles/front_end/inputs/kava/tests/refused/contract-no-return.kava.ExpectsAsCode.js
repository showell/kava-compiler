// refused: contracts: `settle` can reach its end with no `return`, where `ensures result >= 0` goes unproved: end each way out with a `return` (line 2, column 20)
function settle(x)                     {
  if (x >= 0) return 1;
}
print_line(`${settle(1)}`);
