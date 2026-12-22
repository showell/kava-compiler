// A nested `small` without a contract shadows the top-level `small` that
// ensures its result is at most 10: the call reaches the nested one, so
// the top-level `ensures` says nothing of it, and `digit16`'s `requires`
// goes unproved (kava/tests/contracts-shadowed.kava is the near miss).
function small()                                          {
  return 3;
}

function digit16(d     )                                {
  return d;
}

function outer()      {
  function small()      {
    return 100;
  }
  return digit16(small());
}

print_line(`${outer()} ${small()}`);
