function main(xs) {
  let lo = 0;
  let hi = xs.length;
  const end = xs.length;
  while (lo < hi) {
    const mid = Math.trunc((lo + hi) / ( 2));
    if (squeeze()) hi = mid - 1; else lo = mid + 1;
  }
  function squeeze() {
    const m = Math.trunc((lo + hi) / ( 2));
    hi = Math.min(m + 3, end);
    return false;
  }
  return lo;
}




