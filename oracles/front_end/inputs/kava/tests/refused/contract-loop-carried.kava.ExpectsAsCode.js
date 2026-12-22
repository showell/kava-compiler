function digit(n     )                      {
  return n;
}
function digits(k     )      {
  let i      = 0;
  while (i < k) {
    digit(i);
    ++i;
  }
  return i;
}
print_line(`${digits(5)}`);
