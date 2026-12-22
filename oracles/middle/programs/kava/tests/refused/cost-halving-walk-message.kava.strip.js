// Adversarial pass 14: a binary search's halving loop runs log n times, so
// a linear walk in its `if` makes it linearithmic, and the fault says log n.
function searched(xs, x) {
  let lo = 0;
  let hi = (xs.length);
  while (lo < hi) {
    const mid = Math.trunc((lo + hi) / ( 2));
    if (xs.indexOf(x) > mid) lo = mid + 1;
    else hi = mid - 1;
  }
  return lo;
}






console.log(`${searched([1, 3, 5, 7], 5)}`);
