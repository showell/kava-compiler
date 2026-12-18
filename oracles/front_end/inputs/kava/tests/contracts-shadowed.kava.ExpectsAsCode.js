// Contracts found by binding, not by name: a nested function that shares
// a top-level function's name has its own contract, or none.
// kava/tests/refused/contract-shadowed.kava is the near miss.
function byte(b     )                                  {
  return b;
}

function small()                                          {
  return 3;
}

function digit16(d     )                                {
  return d;
}

// The nested `byte` has no `requires`, so 1000 is fine here.
function wide()      {
  function byte(b     )      {
    return b + 1;
  }
  return byte(1000);
}

// The nested `small` ensures its own bound, which proves `digit16`'s.
function inner()      {
  function small()                                          {
    return 15;
  }
  return digit16(small());
}

print_line(`${wide()} ${inner()} ${byte(7)} ${digit16(small())}`);
