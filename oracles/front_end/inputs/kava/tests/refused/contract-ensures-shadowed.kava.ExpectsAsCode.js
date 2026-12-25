// LIE? ensures names parameter x; an inner block's const x shadows it at the return.
function digit16(d: i32): i32                           {
  return d;
}

function f(x: i32): i32                                                               {
  {
    const x = 1000;
    return 999;
  }
}

print_line(`${digit16(f(5))}`);
