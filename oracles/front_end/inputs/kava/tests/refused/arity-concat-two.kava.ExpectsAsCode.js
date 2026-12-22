// One array a call: `xs.concat(ys).concat(zs)` is the near miss, in
// arity-replacements.kava.
const xs        = [1];
const ys        = [2];
const zs        = [3];
print_line(`${xs.concat(ys, zs).join(",")}`);
