// refused: type: `f` has a typed parameter, so it is called only by its name: it can't be taken as a value, since Kava has no function type yet: call `f(...)` (line 5, column 21)
function f(x     )      {
  return x;
}
console.log([1].map(f));
