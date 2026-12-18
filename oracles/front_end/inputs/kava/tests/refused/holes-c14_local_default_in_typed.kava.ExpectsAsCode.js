// refused: defaults: `f`'s parameter `a` has a default value, but a function takes exactly the parameters it declares: drop the default and pass the value at the call (line 4, column 14)
function g()      {
  const xs        = [];
  const f = (a = xs) => {
    a.length = 9;
  };
  f();
  return xs.length;
}
print_line(`${g()}`);
