// refused: `xs` may be spent here: it was handed over at line 5 on a way that reaches here (line 7, column 15)
function keep(    list) { return list.length; }
let xs = [1, 2];
if (xs.length > 1) {
  keep(    xs);
}
print_line(`${xs}`);
