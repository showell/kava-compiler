// A planned walk (x86/roc/LoopInvariants.roc, `is_conversion_call`) keeps
// its conversion's trap: the zero divisor at the walk's third place stops
// the program with checked mode's message, after the lines before it.
function quartered(places       , program     )      {
  let total      = 0;
  for (const place of places) {
    total = total + div_trunc(program, place);
    print_line(`${total}`);
  }
  return total;
}

print_line(`${quartered([4, 2, 0, 1], 12)}`);
