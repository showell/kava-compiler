// A block's own function bound with `const` stays in its block, so the
// later `small()` is the top-level one, whose `ensures` proves `digit16`'s
// `requires`. kava/tests/refused/function-in-block.kava is the near miss.
function digit16(d: i32): i32                           {
  return d;
}

function small(): i32                                     {
  return 3;
}

function outer(n: i32): i32 {
  if (n > 0) {
    const small = (): i32 => 99;
    print_line(`${small()}`);
  }
  return digit16(small());
}

print_line(`${outer(1)}`);
