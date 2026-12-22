function keep(    list) { return list.length; }
let xs = [1, 2];
try {
  keep(    xs);
  throw new Error("late");
} catch (e) {
  print_line(`${xs.length}`);
}
