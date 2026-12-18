// refused: `a` is spent: it was handed over at line 8 (line 9, column 15)
function push(    xs          , x        )               {
  xs.push(x);
  return xs;
}

    let a = [1, 2, 3];
let b = push(    a, 4);
print_line(`${a}`);
print_line(`${b}`);
