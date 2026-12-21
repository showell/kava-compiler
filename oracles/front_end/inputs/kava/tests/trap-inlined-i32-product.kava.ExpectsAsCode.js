// An i32 parameter of an inlined callee is an integer slot of its caller
// (x86/roc/Lowering.roc, `inlined_integers`) and keeps its type's trap: the
// product 46341 * 46341 passes 2^31 - 1 and stops the program with checked
// mode's message. The near miss first: the same products through a
// `number` parameter, which no i32 bounds, print whole.
function mul(x     , y     )      {
  return x * y;
}
function wide(x        , y        )         {
  return x * y;
}
function widened(n     )         {
  let last         = 0;
  for (let i      = 0; i < n; ++i) last = wide(to_number(i) + 46339, to_number(i) + 46339);
  return last;
}
function go(n     )      {
  let last      = 0;
  for (let i      = 0; i < n; ++i) {
    last = mul(i + 46339, i + 46339);
    print_line(`${last}`);
  }
  return last;
}
print_line(`${widened(3)}`);
print_line(`${go(3)}`);
