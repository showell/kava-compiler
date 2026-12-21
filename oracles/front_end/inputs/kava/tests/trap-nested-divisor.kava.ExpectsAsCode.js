// One trap: `divTrunc` by a divisor that is checked arithmetic itself,
// `2 - i`, traps at the division once `i` reaches 2, and its message names
// `divTrunc` at its own place, not the `-` inside it (QUEUE.md, the nested
// trap's labels). The near misses before it print.
function quotient(a     , i     )      {
  return div_trunc(a, 2 - i);
}
print_line(`${quotient(10, 0)}`);
print_line(`${quotient(10, 1)}`);
print_line(`${quotient(10, 2)}`);
