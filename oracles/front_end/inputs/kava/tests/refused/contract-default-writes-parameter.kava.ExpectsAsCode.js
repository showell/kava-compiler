// refused: `n = -1` is an assignment inside an expression: write it as a statement of its own, then use what it sets (line 5, column 25)
function q(x     )                      {
  return x % 4;
}
function m(n     , g = (n = -1))                      {
  return q(n);
}
print_line(`${m(6)}`);
