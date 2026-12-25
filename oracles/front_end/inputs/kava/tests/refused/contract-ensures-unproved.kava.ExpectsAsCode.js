function positive(x: i32): i32                    {
  if (x < 0) return -x;
  return x;
}
print_line(`${positive(3)}`);
