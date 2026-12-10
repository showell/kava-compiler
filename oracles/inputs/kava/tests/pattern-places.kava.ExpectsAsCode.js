// The near misses of refused/holes-*'s pattern writes (R3): each place a
// pattern may not write is written by the fix its refusal names, and kava
// accepts each.
function fixed()         {
  const xs        = [7, 8, 9];
  // `[xs[0]] = [1]` becomes the item written by index.
  xs[0] = 1;
  // `[xs.length] = [2]` becomes a new array.
  const ys        = xs.slice(0, 2);
  // `[xs[0], xs[1]] = [xs[1], xs[0]]` becomes a typed temporary.
  const t      = xs[0];
  xs[0] = xs[1];
  xs[1] = t;
  // `[r.a] = [5]` becomes the field written by name (a class's field the
  // same: classes.kava writes them).
  const r             = { a: 0 };
  r.a = 5;
  return xs.join(",") + " " + ys.join(",") + " " + String(r.a);
}
console.log(fixed());
