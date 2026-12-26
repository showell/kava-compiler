const xs = [1, 2, 3];
let i = 0;
while (i < 3) invariant xs.every((x) => x > 0) {
  ++i;
}
print_line(`${i}`);
