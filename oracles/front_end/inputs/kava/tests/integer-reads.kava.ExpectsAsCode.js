// Values kava proves an integer that js-x86 gets as a double's bits, each
// made an Integer where it arrives (x86/INTEGERS.md, §2, slice 3): a
// call's result, an item read of an i64[] or an i32[], a walked item, a
// captured variable's read and a typed Map's `get`. Each is taken to its
// type's edge and used where an Integer's arithmetic decides the answer
// (a product past int64 traps by `jo`, so the near misses sit beside it).
function kept(x     )      {
  return x;
}
function kept32(x     )      {
  return x;
}
const top      = 9007199254740991;

// A call's result.
print_line(`${kept(top) - kept(1)} ${kept(-top) + kept(1)} ${kept(94906265) * kept(94906265)}`);
print_line(`${kept32(46340) * kept32(46340)} ${kept32(-2147483648) % kept32(-1)} ${div_trunc(kept(-7), kept(2))}`);

// Item reads, at both edges, and a sum that stays inside.
const wide        = [top, -top, 0, 1, -1];
print_line(`${wide[0] - wide[3]} ${wide[1] + wide[3]} ${wide[2] * wide[4]} ${wide[0] % wide[4]} ${div_floor(wide[1], 2)}`);
const narrow        = [2147483647, -2147483648, 46340];
print_line(`${narrow[0] - narrow[0]} ${narrow[2] * narrow[2]} ${div_trunc(narrow[1], 1)} ${narrow[1] % 7}`);

// A walked item.
let total      = 0;
for (const item of wide) {
  total = total + item % 3;
}
let small      = 0;
for (const item of narrow) {
  small = small + div_floor(item, 65536);
}
print_line(`${total} ${small}`);

// A captured variable's read.
function counted()      {
  let count      = kept(top - 2);
  const bump = ()       => {
    count = count + 1;
  };
  bump();
  return count * 1 + 0;
}
print_line(`${counted()}`);

// A typed Map's `get`.
const sizes                   = new Map();
sizes.set("big", top);
sizes.set("small", -3);
print_line(`${sizes.get("big") - 1} ${sizes.get("small") % 2} ${div_floor(sizes.get("small"), 2)}`);

// Copied back into arrays, an untyped one among them, and printed.
const copied        = [wide[0], wide[1], kept(0) * kept(-1)];
const loose = [wide[0], narrow[1], kept(0)];
print_untyped(copied.join(","), loose, copied[2]);
function print_untyped(...values) {
  print_line(values.join(" "));
}
