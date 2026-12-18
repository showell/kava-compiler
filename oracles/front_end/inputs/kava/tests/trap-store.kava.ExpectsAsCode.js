// An item store outside its array traps, as a read outside it does: the
// near misses overwrite an item and append at the length, then a store one
// past the length stops the program.
function put(xs       , i     , v     )      {
  xs[i] = v;
  return xs.length;
}
const xs        = [4, 5];
print_line(`${put(xs, 0, 7)} ${put(xs, 2, 8)} ${xs.join(",")}`);
print_line(`${put(xs, 4, 9)}`);
