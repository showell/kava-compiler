// refused: type: `sep` is a built-in's text, a string, but it is number: pass a string (line 3, column 18)
function f(xs          , sep        )         {
  return xs.join(sep);
}
console.log(f([1, 2], 0));
