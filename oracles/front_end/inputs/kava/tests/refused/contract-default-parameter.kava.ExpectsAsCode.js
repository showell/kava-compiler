// refused: defaults: `h`'s parameter `a` has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call (line 5, column 12)
function q(x     )                      {
  return x % 4;
}
function h(a = q(-7)) {
  return a;
}
print_line(`${h()}`);
