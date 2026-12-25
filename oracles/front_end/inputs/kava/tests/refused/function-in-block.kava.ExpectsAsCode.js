// JavaScript outside strict mode lets a block's function declaration reach
// past the block, so the later `small()` would run the block's `small` (99),
// not the top-level one whose `ensures` kava trusts there.
// kava/tests/block-const-function.kava is the near miss.
function digit16(d: i32): i32                           {
  return d;
}

function small(): i32                                     {
  return 3;
}

function outer(n: i32): i32 {
  if (n > 0) {
    function small(): i32 {
      return 99;
    }
    print_line(`${small()}`);
  }
  return digit16(small());
}

print_line(`${outer(1)}`);
