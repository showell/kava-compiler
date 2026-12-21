// The near misses of the `.length` a `requires` refuses
// (kava/tests/refused/contract-length-record.kava): the length of an array
// literal, of a string and of a parameter typed as an array proves
// `requires 0 <= k` at a call.
function from(n     , k     )                      {
  let count      = 0;
  for (let j      = k; j < n; ++j) ++count;
  return count;
}

function passed(xs       )      {
  return from(5, xs.length);
}

const ys        = [1, 2, 3];
const s         = "ab";
print_line(`${from(5, ys.length)} ${from(5, s.length)} ${passed([1])}`);
