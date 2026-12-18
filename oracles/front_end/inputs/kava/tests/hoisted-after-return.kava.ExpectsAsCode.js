// A function declared after a final `return` is hoisted to its block's
// start, not run where it is written, so the `return` is the last
// statement that runs and the function can't reach its end. The near miss,
// refused/type-reaches-end-hoisted.kava, declares one after an `if` that
// can fall through.
function measured(xs       )      {
  return xs.length + peek();
  function peek()      {
    return xs[0];
  }
}

function chosen(x     )      {
  if (x > 0) return x;
  return twice(x);
  function twice(y     )      {
    return y * 2;
  }
  function unused()      {
    return 0;
  }
}

print_line(`${measured([4, 5, 6])} ${chosen(3)} ${chosen(-2)}`);
