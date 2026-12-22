// LIE? `own x` hands over the top-level const x; a block's own let x, bound textually later, hides it.
function keep(    text) {
  return text.length;
}

const x = ["a"];
{
      let x = ["b"];
  print_line(`${x.length}`);
}
print_line(`${keep(    x)}`);
