function byte(b     )                                  {
  return b;
}
function low(d     )      {
  return byte(d & -1);
}
print_line(`${low(7)}`);
