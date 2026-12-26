// A record's `length` proves no `requires 0 <= k`: it is whatever the
// record holds, here below 0.
function spin(n, k) requires 0 <= k {
  let count = 0;
  for (let j = k; j < n; ++j) ++count;
  return count;
}

const o = { length: 0 - 1000000 };
print_line(`${spin(3, o.length)}`);
