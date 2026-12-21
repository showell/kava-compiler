// refused: contracts: `small` is written elsewhere, so a call of it may reach another function: a contract stands on a function whose name is never written: take the write out, or the clause off (line 7, column 23)
// LIE? a contracted function's binding is written; its ensures still trusted.
function digit16(d     )                                {
  return d;
}

function small()                                          {
  return 3;
}

function big()      {
  return 99;
}

small = big;
print_line(`${digit16(small())}`);
