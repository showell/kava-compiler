// LIE? a contracted function's binding is written; its ensures still trusted.
function digit16(d: i32): i32 requires 0 <= d && d < 16 {
  return d;
}

function small(): i32 ensures 0 <= result && result <= 10 {
  return 3;
}

function big(): i32 {
  return 99;
}

small = big;
print_line(`${digit16(small())}`);
