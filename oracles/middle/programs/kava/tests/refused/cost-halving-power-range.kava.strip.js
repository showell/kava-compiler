function main(xs) {
  let lo = 0;
  let hi = (Math.floor(Math.sqrt((xs.length))));
  while (lo < hi) {
    const mid = Math.trunc((lo + hi) / ( 2));
    if (mid < 0) hi = mid - 1; else lo = mid + 1;
  }
  return lo;
}




