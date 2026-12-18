// A plain `continue` in a nested loop and a `break` out of an outer loop by
// its label are accepted: each leaves forward. A labelled `continue` is
// refused (refused/continue-labelled-for.kava,
// refused/continue-labelled-for-of.kava); the second loop here is the fix
// its refusal names, a flag set before a `break` and tested with a plain
// `continue`.
let total      = 0;
outer: for (let i      = 0; i < 6; i++) {
  for (let j      = 0; j < 6; j++) {
    if ((i + j) % 2 === 0) continue;
    if (i * j > 8) break outer;
    total += i * j;
  }
}
print_line(`${total}`);
let kept      = 0;
for (let i      = 0; i < 5; i++) {
  let skip          = false;
  for (let j      = 0; j < 5; j++) {
    if (j > i) {
      skip = true;
      break;
    }
  }
  if (skip) continue;
  kept += i;
}
print_line(`${kept}`);
