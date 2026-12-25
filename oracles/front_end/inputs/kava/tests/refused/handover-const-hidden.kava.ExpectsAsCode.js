// LIE? `own x` hands over the top-level const x; a block's own let x, bound textually later, hides it.
function keep(own text) {
  return text.length;
}

const x = ["a"];
{
  own let x = ["b"];
  print_line(`${x.length}`);
}
print_line(`${keep(own x)}`);
