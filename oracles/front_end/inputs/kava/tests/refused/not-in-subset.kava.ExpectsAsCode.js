// refused: the program without its additions is not in the JavaScript subset: unsupported: `var` (use `let` or `const`) (line 3, column 3)
function f(x        )                        {
  var y = x;
  return y;
}
print_line(`${f(1)}`);
