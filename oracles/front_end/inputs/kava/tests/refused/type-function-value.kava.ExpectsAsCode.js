// refused: type: `f` has a typed parameter, so it is called only by its name: it can't be taken as a value, since Kava has no function type yet: call `f(...)` (line 5, column 23)
function f(x     )      {
  return x;
}
print_line(`${[1].map(f)}`);
