// A labelled block ends each way with a `return` when no `break` inside it
// leaves it by its label: a `break` to another label, or of a loop inside,
// stays inside. The near miss, a `break` to the block's own label, is
// refused/type-reaches-end-labelled.kava.
function f(c         )      {
  out: {
    inner: {
      if (c) break inner;
    }
    for (let i      = 0; i < 3; i++) {
      if (i > 1) break;
    }
    return 1;
  }
}

function g(c         )      {
  out: {
    if (c) break out;
    return 1;
  }
  return 2;
}

print_line(`${f(true)} ${f(false)} ${g(true)} ${g(false)}`);
