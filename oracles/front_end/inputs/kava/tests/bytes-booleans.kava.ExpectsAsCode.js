// A `boolean[]` laid out as bytes by js-x86 (x86/roc/LaidOut.roc, slice B1
// of the typed-array design): made by literals and by pushes past its first
// room (8) and its doublings, read and written at an index and at its
// length, its `length` after each, joined, printed short, empty and long
// (node's columns), passed to a function and returned, and tested in an
// `if` and an `&&`, the read and its jump as one (slice B2). Every array
// stays in functions' locals, so the program lays them out.
function grown(n     )            {
  const flags            = [];
  for (let i      = 0; i < n; i++) flags.push(i % 3 === 0);
  return flags;
}
function ones(flags           )      {
  let count      = 0;
  const n      = flags.length;
  for (let i      = 0; i < n; i++) {
    if (flags[i]) count++;
  }
  return count;
}
function pairs(flags           )      {
  let count      = 0;
  for (let i      = 0; i + 1 < flags.length; i++) {
    if (flags[i] && !flags[i + 1]) count++;
  }
  return count;
}
function main()       {
  const empty            = [];
  console.log(empty, empty.length, empty.join(","));
  const few            = [true, false, true];
  console.log(few, few.length, few[0], few[1], few[2]);
  few[1] = true;
  few[3] = false;
  few[few.length] = true;
  console.log(few, few.length, few.join("-"));
  const sizes        = [7, 8, 9, 16, 17, 64, 65];
  for (const n of sizes) {
    const g            = grown(n);
    console.log(n, g.length, ones(g), pairs(g), g.push(true), g.length, g[n]);
  }
  console.log(grown(40));
  console.log(grown(12).join(""));
}
main();
