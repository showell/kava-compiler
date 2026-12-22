// Integer literals alone take their type from where they go, so an array
// of them agrees on no type and its length isn't known: the near miss of
// inferred-array.kava. Type it: `const v: i64[] = [1, 2, 3]`.
function sized()      {
  const v = [1, 2, 3];
  return v.length;
}
print_line(`${sized()}`);
