// refused: defaults: `m`'s parameter `g` has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call (line 5, column 20)
function q(x     )                      {
  return x % 4;
}
function m(n     , g = (n = -1))                      {
  return q(n);
}
print_line(`${m(6)}`);
