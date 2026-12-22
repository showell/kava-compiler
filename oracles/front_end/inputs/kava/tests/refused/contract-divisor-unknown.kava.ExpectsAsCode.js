function small(q     )                        {
  return q;
}
function share(a     , b     )                                  {
  return small(div_trunc(a, b));
}
print_line(`${share(50, 2)}`);
