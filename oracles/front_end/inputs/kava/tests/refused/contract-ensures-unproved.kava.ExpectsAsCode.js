function positive(x     )                         {
  if (x < 0) return -x;
  return x;
}
print_line(`${positive(3)}`);
