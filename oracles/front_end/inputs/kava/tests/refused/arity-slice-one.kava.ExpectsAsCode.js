// refused: arity: `a string's slice` takes exactly 2 arguments, and is given 1: pass both ends, `slice(start, s.length)` (line 3, column 17)
function f(s        , i     )         {
  return s.slice(i);
}
print_line(`${f("abc", 1)}`);
