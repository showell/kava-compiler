// refused: `small` is a function declared inside a block: declare it at the top of a function or the program, or bind it with `const` (line 16, column 5)
// JavaScript outside strict mode lets a block's function declaration reach
// past the block, so the later `small()` would run the block's `small` (99),
// not the top-level one whose `ensures` kava trusts there.
// kava/tests/block-const-function.kava is the near miss.
function digit16(d     )                                {
  return d;
}

function small()                                          {
  return 3;
}

function outer(n     )      {
  if (n > 0) {
    function small()      {
      return 99;
    }
    print_line(`${small()}`);
  }
  return digit16(small());
}

print_line(`${outer(1)}`);
