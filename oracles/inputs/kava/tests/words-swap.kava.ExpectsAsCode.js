// fib's shape in small (benchmark_kava_programs/fibonacci_bignum.kava): two
// `i64[]`s of base-10 limbs added into each other in place, pushing a limb
// past the end, their names swapped between steps. js-x86 lays both out as
// 64-bit integers (x86/ARRAY_LAYOUTS.md, W1a).
const BASE      = 10;
function addInto(a       , b       )       {
  const aLength      = a.length;
  const bLength      = b.length;
  let carry      = 0;
  let i      = 0;
  while (i < aLength) {
    const s      = a[i] + b[i] + carry;
    carry = s >= BASE ? 1 : 0;
    a[i] = s - carry * BASE;
    i = i + 1;
  }
  while (i < bLength) {
    const s      = b[i] + carry;
    carry = s >= BASE ? 1 : 0;
    a.push(s - carry * BASE);
    i = i + 1;
  }
  if (carry > 0) a.push(carry);
}
function digits(limbs       )         {
  let s         = "";
  let i      = limbs.length - 1;
  while (i >= 0) {
    s = s + limbs[i];
    i = i - 1;
  }
  return s;
}
function main()       {
  let lo        = [0];
  let hi        = [1];
  let j      = 0;
  while (j < 30) {
    addInto(lo, hi);
    const t        = lo;
    lo = hi;
    hi = t;
    j = j + 1;
  }
  console.log("F(30) is " + digits(lo) + ", F(31) is " + digits(hi));
}
main();
