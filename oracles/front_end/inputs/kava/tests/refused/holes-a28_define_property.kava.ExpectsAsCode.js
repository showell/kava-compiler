// refused: builtins: `Object.defineProperty` isn't one of kava's `Object` members, which are `keys`, `values` and `entries`: anything else reaches past the rules that hold the builtins (line 4, column 9)
function g()      {
  const xs        = [];
  Object.defineProperty(xs, "length", { value: 4 });
  return xs.length;
}
print_line(`${g()}`);
