// A product its loop makes before its head, not an index, keeps its range
// test at the `*`: it traps there, at the first pass, with its message.
function alone(x     , y     , n     )      {
  const a      = x % 1073741824;
  const b      = y % 1073741824;
  let total      = 0;
  for (let j      = 0; j < n; j++) {
    total = total + a * b;
  }
  return total;
}
console.log(alone(1000000000, 10000000, 0));
console.log(alone(1000000000, 10000000, 2));
