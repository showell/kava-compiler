// A nested `small` without a contract shadows the top-level `small` that
// ensures its result is at most 10: the call reaches the nested one, so
// the top-level `ensures` says nothing of it, and `digit16`'s `requires`
// goes unproved (kava/tests/contracts-shadowed.kava is the near miss).
function small(): i32                                     {
  return 3;
}

function digit16(d: i32): i32                           {
  return d;
}

function outer(): i32 {
  function small(): i32 {
    return 100;
  }
  return digit16(small());
}

print_line(`${outer()} ${small()}`);
