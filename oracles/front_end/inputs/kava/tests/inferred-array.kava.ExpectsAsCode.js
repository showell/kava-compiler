// An array written out with no typed place, its items agreeing on one
// scalar type (an integer literal among them fitting it), is inferred: its
// `.length` is an i64, a builtin's answer, as a string literal's is. It fits no typed place and may reach untyped code,
// so nothing else of it is known. The near misses: integer literals alone
// agree on no type (refused/inferred-array-literals.kava), and an inferred
// array fits no typed array place (refused/inferred-array-place.kava).
function counted(n     )      {
  let count      = 0;
  const words = ["a", "b", "c"];
  for (let j      = words.length; j < n; ++j) ++count;
  return count;
}

function sized(a     , b     )      {
  const pair = [a, b, 7];
  return pair.length + ["p", "q"].length;
}

function shown(xs) {
  return xs.join("-");
}

const kept = ["x", "y"];
print_untyped(counted(5), sized(1, 2), shown(kept));
function print_untyped(...values) {
  print_line(values.join(" "));
}
