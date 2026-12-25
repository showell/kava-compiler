function small(q: i64): i64                   {
  return q;
}
function share(a: i64, b: i64): i64                             {
  return small(div_trunc(a, b));
}
print_line(`${share(50, 2)}`);
