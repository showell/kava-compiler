// Array headers read once (wasm/roc/HeaderLocals.roc): a function that only
// reads its array's items and length reads its header once; ones that push,
// store, reassign the array or pass it on keep their reloads, and each sees
// the array as it is after its own change, as do near misses: a
// reassignment after the loop, one in a branch never taken, and a copy
// reassigned.
function total(a: i64[]): i64 {
  let s: i64 = 0;
  for (let i: i64 = 0; i < a.length; ++i) s = s + a[i];
  return s;
}
function grown(a: i64[]): i64 {
  let s: i64 = 0;
  for (let i: i64 = 0; i < 3; ++i) {
    a.push(i);
    s = s + a.length + a[a.length - 1];
  }
  return s;
}
function stored(a: i64[]): i64 {
  let s: i64 = 0;
  for (let i: i64 = 0; i < a.length; ++i) {
    a[i] = a[i] * 2;
    s = s + a[i];
  }
  return s;
}
function swapped(a: i64[], b: i64[]): i64 {
  let s: i64 = 0;
  for (let i: i64 = 0; i < 2; ++i) {
    s = s + a.length + a[0];
    a = b;
  }
  return s;
}
function passed(a: i64[]): i64 {
  let s: i64 = 0;
  for (let i: i64 = 0; i < 2; ++i) s = s + grown(a) + a.length;
  return s;
}
function after(a: i64[], b: i64[]): i64 {
  let s: i64 = 0;
  for (let i: i64 = 0; i < 2; ++i) s = s + a.length + a[1];
  a = b;
  return s + a.length;
}
function untaken(a: i64[], b: i64[]): i64 {
  let s: i64 = 0;
  for (let i: i64 = 0; i < a.length; ++i) {
    s = s + a[i];
    if (s > 1000) a = b;
  }
  return s + a.length;
}
function copied(a: i64[], b: i64[]): i64 {
  let c: i64[] = a;
  let s: i64 = 0;
  for (let i: i64 = 0; i < 2; ++i) {
    s = s + c.length + c[0];
    c = b;
  }
  return s + a.length;
}
const xs: i64[] = [1, 2, 3];
print_line(`${total(xs)}`);
print_line(`${grown(xs)} ${xs.length}`);
print_line(`${stored(xs)} ${total(xs)}`);
print_line(`${swapped([5, 6], [7, 8, 9])}`);
print_line(`${passed(xs)} ${xs.length}`);
print_line(`${after([1, 2], [3, 4, 5])}`);
print_line(`${untaken([1, 2], [3, 4, 5])}`);
print_line(`${copied([1, 2], [3, 4, 5])}`);
