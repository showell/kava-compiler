// Typed integers js-x86 keeps as integers (x86/INTEGERS.md). Each value
// comes back from a call, so js-x86 knows only its type's range, and each
// operation at the range's edge runs in int64 with its trap's test. These
// are the near misses; each trap has a program of its own
// (trap-integer-*.kava).
function kept(x     )      {
  return x;
}
function kept32(x     )      {
  return x;
}
const top      = kept(9007199254740991);
const zero      = kept(0);
const one      = kept(1);
const half      = kept(4503599627370496);
print_line(`${top + zero} ${top - one + one} ${half + (half - one)} ${-top} ${zero - top}`);
const root      = kept(94906265);
print_line(`${root * root} ${-root * root}`);
let product      = kept(3);
product *= root;
product -= one;
print_line(`${product}`);
const small      = kept32(46340);
const least      = kept32(-2147483648);
print_line(`${small * small} ${least % kept32(-1)} ${least + kept32(2147483647)}`);

// A typed `let` a closure captures stays a value in its cell.
function captured()      {
  let count      = kept(5);
  const bump = ()       => {
    count = count + 1;
  };
  bump();
  count = count * 2;
  return count;
}
print_line(`${captured()}`);

// A typed `let` in a scope that holds a closure, which none captures: a
// box of the frame, stepped and written as an integer.
function boxed()      {
  let n      = kept(2);
  ++n;
  n = n * 3;
  const f = ()      => 1;
  return n + f();
}
print_line(`${boxed()}`);

// A `for ... of` over an i64[], its item typed: the walk's hidden places
// stay as they are.
const items        = [kept(1), kept(2), kept(40)];
let total      = 0;
for (const item of items) {
  total = total + item - one;
}
print_line(`${total}`);

// A typed counter in a loop js-x86 places twice (Versioning), its fast copy's
// slots twins of the integer slots; x86/kava.shale runs this program in
// `guardsflip` mode too, where every side exit runs.
function scaled(values       , by     )      {
  let sum      = 0;
  let steps      = 0;
  for (let i      = 0; i < values.length; ++i) {
    sum = sum + values[i] * by;
    ++steps;
  }
  return sum + steps;
}
print_line(`${scaled([kept(1), kept(2), kept(3), kept(4), kept(5), kept(6), kept(7), kept(8), kept(9), kept(10)], kept(1000))}`);

// Integer parameters (x86/INTEGERS.md, §4): an ordinary function's take
// Integers from every call, a literal's and a double's alike; an arrow's
// stay as they are; and a parameter the function writes keeps its type.
const twice = (x     )      => {
  return x * 2;
};
function countdown(n     , by     )      {
  let steps      = 0;
  while (n > 0) {
    n = n - by;
    ++steps;
  }
  return steps * 100 + n;
}
print_line(`${twice(half - one)} ${countdown(10, 3)} ${countdown(top, kept(3002399751580331))}`);

// A constructor's and a method's i64 parameters take no Integer from their
// calls (only an ordinary function's do); a typed `let` in the method is
// an integer slot all the same.
class Scale {
  constructor(by     ) {
    print_line(`${by * kept(2)}`);
  }
  times(x     )      {
    let y      = x * kept(3);
    ++y;
    return y;
  }
}
const scale = new Scale(kept(5));
print_line(`${scale.times(kept(7))} ${scale.times(1000)} ${scale.times(kept(3002399751580330))}`);
