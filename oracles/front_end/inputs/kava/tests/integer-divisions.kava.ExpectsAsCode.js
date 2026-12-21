// Division and remainder of typed integers (x86/INTEGERS.md, §3): js-x86
// does `%`, `divTrunc` and `divFloor` of two Integers by a 64-bit `idiv`.
// Every sign pair, the sizes at each type's edge and one past, and the
// answers that are -0 in doubles, which an integer holds as 0. The rows
// are done three ways: through functions whose parameters are Integers of
// their type's range, inline on item reads, and with a literal divisor.
// The traps have programs of their own (trap-remainder.kava,
// trap-quotient-zero.kava, trap-quotient-past.kava, trap-floor-past.kava).
function rem(a     , b     )      {
  return a % b;
}
function quotient(a     , b     )      {
  return div_trunc(a, b);
}
function floor(a     , b     )      {
  return div_floor(a, b);
}
function rem32(a     , b     )      {
  return a % b;
}
function quotient32(a     , b     )      {
  return div_trunc(a, b);
}
function floor32(a     , b     )      {
  return div_floor(a, b);
}
function row(a     , b     )       {
  print_line(`${a} ${b} ${rem(a, b)} ${quotient(a, b)} ${floor(a, b)}`);
}
function row32(a     , b     )       {
  print_line(`${a} ${b} ${rem32(a, b)} ${quotient32(a, b)} ${floor32(a, b)}`);
}

const pairs        = [7, 2, -7, 2, 7, -2, -7, -2, 6, 3, -6, 3, 6, -3, -6, -3, 0, 5, 0, -5, 1, 2, -1, 2, 1, -2, -1, -2];
let k      = 0;
while (k + 1 < pairs.length) {
  row(pairs[k], pairs[k + 1]);
  row32(to_i32(pairs[k]), to_i32(pairs[k + 1]));
  print_line(`${pairs[k] % pairs[k + 1]} ${div_trunc(pairs[k], pairs[k + 1])} ${div_floor(pairs[k], pairs[k + 1])}`);
  k = k + 2;
}

// i64's edge, ±(2^53 - 1), and its divisors of size 1, 2 and itself.
const top      = 9007199254740991;
row(top, -1);
row(-top, -1);
row(-top, 1);
row(top, 2);
row(-top, 2);
row(-top, -2);
row(top, top);
row(-top, top);
row(1, -top);
row(-1, top);
row(top - 1, top);
row(-top + 1, -top);

// i32's edge: -2^31 by -1 traps for the quotients (trap-quotient-past.kava,
// trap-floor-past.kava); its remainder is 0. One inside it on either side.
const least      = -2147483648;
const most      = 2147483647;
print_line(`${rem32(least, -1)} ${rem32(least, 1)} ${rem32(least, most)} ${rem32(most, least)}`);
row32(least + 1, -1);
row32(least, 1);
row32(least, 2);
row32(least, 3);
row32(most, -1);
row32(most, -2);
row32(most, least);
row32(least, most);

// A literal divisor, the dividend of either sign.
let walked      = 0;
for (let i      = -9; i < 10; ++i) {
  walked = walked * 3 + i % 4 + div_trunc(i, 4) * 5 + div_floor(i, -4) * 7;
}
print_line(`${walked}`);

// `%=` of an integer slot.
let left      = -17;
left %= 5;
let right      = 17;
right %= -5;
print_line(`${left} ${right}`);
