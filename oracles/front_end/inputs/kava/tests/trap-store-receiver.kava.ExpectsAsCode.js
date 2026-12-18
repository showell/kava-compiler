// `reverse` answers its receiver as the receiver's own type, so a store
// through what it answers is a typed array's store, and traps past the end
// (design P3-N2: the `Receiver` use is honest because of this).
function flipped(xs       )      {
  const a = xs.reverse();
  a[1] = 0;
  a[5] = 1;
  return a.length;
}
print_line(`${flipped([1, 2, 3])}`);
