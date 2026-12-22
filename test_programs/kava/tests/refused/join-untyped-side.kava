// A typed array meeting a side with no type at `||` would give the local
// no type, so a store through it would go unheld: the 0 below would land in
// a boolean[]. The near miss, both sides boolean[], is joins.kava.
const xs: boolean[] = [true, false];
const ys = xs || [];
ys[0] = 0;
for (const c of xs) {
  if (c) print_line("yes"); else print_line("no");
}
