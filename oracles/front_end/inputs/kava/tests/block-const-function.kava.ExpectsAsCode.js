// A block's own function bound with `const` stays in its block, so the
// later `small()` is the top-level one, whose `ensures` proves `digit16`'s
// `requires`. kava/tests/refused/function-in-block.kava is the near miss.
function digit16(d     )                                {
  return d;
}

function small()                                          {
  return 3;
}

function outer(n     )      {
  if (n > 0) {
    const small = ()      => 99;
    print_line(`${small()}`);
  }
  return digit16(small());
}

print_line(`${outer(1)}`);
