function grow(      xs) {
  xs.push(1);
  return xs.length;
}
let ys = [];
expect grow(      ys) === 1;
print_line(`${ys.length}`);
