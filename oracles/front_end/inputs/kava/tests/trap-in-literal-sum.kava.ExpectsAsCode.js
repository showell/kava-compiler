// A ternary of two literals is a literal, so `1 + (...)` types it twice
// (KavaTyping's `once_each`): its test's `%` is met twice, and the checked
// build once wrote two overlapping edits for it and stopped. Each trap is
// written once now. The sum counts the even numbers below n; the near miss,
// `*` in the same place, wrote its check twice but ran.
function evens(n     )      {
  let picked      = 0;
  for (let i      = 0; i < n; i++) picked = picked + (i % 2 === 0 ? 1 : 0);
  return picked;
}
function doubled(i     )      {
  return 1 + (i * 2 === 0 ? 1 : 0);
}
print_line(`${evens(5)}`);
print_line(`${doubled(0)} ${doubled(3)}`);
