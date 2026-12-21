// An inlined callee that writes its own i32 parameter (`x = x + x`)
// writes the caller's integer slot (x86/roc/Lowering.roc,
// `inlined_integers`), whose trap still holds: 2^30 + 1 doubled passes
// 2^31 - 1. The near miss first: the same writes to an i64 parameter,
// whose range holds them.
function twice(x     )      {
  x = x + x;
  return x;
}
function twice64(x     )      {
  x = x + x;
  return x;
}
function wide(n     )      {
  let last      = 0;
  for (let i      = 0; i < n; ++i) last = twice64(1073741822 + i);
  return last;
}
function go(n     )      {
  let last      = 0;
  for (let i      = 0; i < n; ++i) {
    last = twice(1073741822 + i);
    print_line(`${last}`);
  }
  return last;
}
print_line(`${wide(4)}`);
print_line(`${go(4)}`);
