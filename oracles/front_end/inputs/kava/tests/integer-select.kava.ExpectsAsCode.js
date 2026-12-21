// A conditional of two integer arms after a compare of two integers is made
// with no jump in js-x86 (x86/roc/Lowering.roc, `integer_select`): arms 1
// and 0 either way round (a `setcc`) wherever the answer goes, and two
// other literals, a top-level const, and two integer variables (a `cmov`)
// stored into an integer variable, after each of the six compares, each on
// both sides of its boundary. Fib's carry is one, in a loop. Beside them,
// the near misses that keep the branch: a `cmov`'s arms returned or added
// as they are (the answer goes on as a double), an arm that calls, an arm
// of a `number` variable, a literal past 2^53, a literal -0, and an arm
// with a side effect, each on both ways.
const BASE      = 10000000;
const BIG         = 9007199254740994;

function carry(s     )      {
  return s >= BASE ? 1 : 0;
}
function notCarry(s     )      {
  return s >= BASE ? 0 : 1;
}
function pick(a     , b     )      {
  return a < b ? 7 : -3;
}
function upTo(a     , b     )      {
  const r      = a <= b ? BASE : -1;
  return r;
}
function above(a     , b     , x     , y     )      {
  let r      = 0;
  r = a > b ? x : y;
  return r;
}
function same(a     , b     , x     , y     )      {
  const r      = a === b ? x : y;
  return r;
}
function apart(a     , b     , x     )      {
  let r      = 1;
  r += a !== b ? x : 0;
  return r - 1;
}
function small(a     , b     )      {
  const r      = a < b ? 2147483647 : -2147483648;
  return r;
}
function widened(a     , b     )      {
  return (a < b ? 2147483647 : 0) + 1;
}

// Near misses: the branch stays.
function twice(x     )      {
  return x * 2;
}
function called(a     , b     )      {
  return a < b ? twice(a) : 0;
}
function doubled(a     , b     , d        )         {
  return a < b ? d : 0;
}
function past(a     , b     )         {
  return a < b ? 9007199254740994 : 0;
}
function held(a     , b     )         {
  return a < b ? BIG : 1;
}
function negativeZero(a     , b     )         {
  return a < b ? -0 : 1;
}
let counted      = 0;
function bump()      {
  const was      = counted;
  ++counted;
  return was;
}
function stepped(a     , b     )      {
  return a < b ? bump() : 0;
}

// Fib's step: a += b in base 10^7 limbs, the carry chosen with no jump.
function addInto(a       , b       )       {
  let c      = 0;
  let i      = 0;
  while (i < a.length) {
    const s      = a[i] + b[i] + c;
    c = s >= BASE ? 1 : 0;
    a[i] = s - c * BASE;
    i = i + 1;
  }
  if (c > 0) a.push(c);
}

print_line(`${carry(9999999)} ${carry(10000000)} ${carry(10000001)} ${carry(-5)}`);
print_line(`${notCarry(9999999)} ${notCarry(10000000)} ${notCarry(10000001)}`);
print_line(`${pick(1, 2)} ${pick(2, 2)} ${pick(3, 2)} ${pick(-9007199254740991, 9007199254740991)}`);
print_line(`${upTo(1, 2)} ${upTo(2, 2)} ${upTo(3, 2)}`);
print_line(`${above(3, 2, 11, 12)} ${above(2, 2, 11, 12)} ${above(1, 2, 11, 12)}`);
print_line(`${above(5, 4, -9007199254740991, 9007199254740991)} ${above(4, 5, -9007199254740991, 9007199254740991)}`);
print_line(`${same(4, 4, 5, 6)} ${same(4, 3, 5, 6)} ${same(-1, -1, 0, 1)}`);
print_line(`${apart(4, 4, 8)} ${apart(4, 5, 8)} ${apart(5, 4, -8)}`);
print_line(`${small(1, 2)} ${small(2, 2)} ${small(-2147483648, 2147483647)}`);
print_line(`${widened(1, 2)} ${widened(2, 1)}`);
print_line(`${called(1, 2)} ${called(2, 1)} ${doubled(1, 2, 0.5)} ${doubled(2, 1, 0.5)}`);
print_line(`${past(1, 2)} ${past(2, 1)} ${held(1, 2)} ${held(2, 1)}`);
print_line(`${negativeZero(1, 2)} ${negativeZero(2, 1)} ${1 / negativeZero(1, 2)}`);
print_line(`${stepped(1, 2)} ${stepped(2, 1)} ${stepped(1, 2)} ${counted}`);
const x        = [9999999, 9999999, 5];
const y        = [1, 0, 4];
addInto(x, y);
print_line(x.join(" "));
const z        = [9999999, 9999999];
addInto(z, [9999999, 9999999]);
print_line(z.join(" "));
