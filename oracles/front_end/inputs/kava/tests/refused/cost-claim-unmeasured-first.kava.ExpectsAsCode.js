// refused: a `cost` claim on `inner`, which has no `size` generator, isn't enforced yet, so a program can't use it (line 5, column 27)
// A claim with no `size` generator is refused first, before its untyped
// parameter: typing it would only meet this refusal next.
function outer(ys       )      {
  function inner(xs)                             {
    let s      = 0;
    for (const x of xs) s += x;
    return s;
  }
  return inner(ys);
}

print_line(`${outer([1, 2])}`);
