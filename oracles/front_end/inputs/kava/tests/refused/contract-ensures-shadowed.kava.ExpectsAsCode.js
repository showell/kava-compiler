// LIE? ensures names parameter x; an inner block's const x shadows it at the return.
function digit16(d     )                                {
  return d;
}

function f(x     )                                                                    {
  {
    const x = 1000;
    return 999;
  }
}

print_line(`${digit16(f(5))}`);
