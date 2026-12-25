function grow(inout xs) {
  xs.push(1);
  return xs.length;
}
let ys = [];
expect grow(inout ys) === 1;
print_line(`${ys.length}`);
