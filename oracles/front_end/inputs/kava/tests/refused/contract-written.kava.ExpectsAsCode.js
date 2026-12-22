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
