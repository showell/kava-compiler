function half(x) requires x >= 0 {
  return x;
}
const f = half;
print_line(`${f(4)}`);
