function digit16(d: i32): i32 requires 0 <= d && d < 16 {
  return d;
}
function digit_sum(n: i32): i32 {
  let v: i32 = n;
  let sum: i32 = 0;
  while (v !== 0) {
    sum += digit16(v % 16);
    v = div_trunc(v, 16);
  }
  return sum;
}
print_line(`${digit_sum(-255)}`);
