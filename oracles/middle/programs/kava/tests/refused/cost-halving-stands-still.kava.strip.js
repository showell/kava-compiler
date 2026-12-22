function last_at_most(xs, x) {
  let lo = 0;
  let hi = (xs.length - 1);
  while (lo < hi) {
    const mid = Math.trunc((lo + hi) / ( 2));
    if (xs[mid] <= x) lo = mid;
    else hi = mid - 1;
  }
  return lo;
}






