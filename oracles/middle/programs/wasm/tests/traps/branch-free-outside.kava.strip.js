// trap: kava: item read outside the array: `[]`
// A branch-free count's read past the end is skipped while a read before it
// is false, and traps, with checked mode's message, once all before it are
// true.
function counted(xs, flags, n) {
  let count = 0;
  for (let k = 0; k < n; ++k) {
    const on = flags[k];
    if (on && xs[k]) ++count;
  }
  return count;
}
console.log(`${counted([true, true], [true, true, false, false], 4)}`);
console.log(`${counted([true, true], [true, true, true, false], 4)}`);
