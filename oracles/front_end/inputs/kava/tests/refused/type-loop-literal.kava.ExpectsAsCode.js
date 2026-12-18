// refused: type: `t + x` has no known type (`x` is an item of an array written in the loop's head, which has no type), and `t` is i32: write the array as a typed const before the loop, and loop over it: `const items: i32[] = [...]; for (const x of items)` (line 4, column 34)
function total()      {
  let t      = 0;
  for (const x of [1, 2, 3]) t = t + x;
  return t;
}
print_line(`${total()}`);
