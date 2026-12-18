// `a.concat(b)` of arrays of one scalar type is a fresh array of that
// type: `a` and `b` copied in order, neither of them changed. A copy is
// `[...xs]` (concat takes exactly one argument). The near misses, an argument that is a
// scalar and one of another type, are refused/concat-scalar-argument.kava
// and refused/concat-other-type.kava.
function joined(xs       , ys       )        {
  return xs.concat(ys).concat(xs);
}

function counted(words          )      {
  const both           = words.concat(words);
  return both.length;
}

function grown(xs       )        {
  const copy        = [...xs];
  copy.push(9);
  return copy;
}

const xs        = [1, 2];
const ns        = [5];
print_line(`${joined(xs, [3]).join(",")} ${counted(["a", "b"])} ${grown(ns).join(",")} ${ns.length}`);
