// The near misses of refused/holes-*.kava's flows: each place a value
// reaches a name, written so a typed array, record or Map never reaches an
// untyped one (LANGUAGE.md 2.6).
const XS        = [1, 2, 3];

// F6: a parameter takes no default value (refused/holes-b07_*.kava and
// the others are refused so now): each call passes it.
function first(xs       )      {
  return xs[0];
}
function scaled(k) {
  return k * 10;
}

// F8: a pattern's default is a scalar.
function unpacked() {
  const [a = 5] = [];
  const { b = 6 } = {};
  return a + b;
}

// F12: a callback written in place, an arrow or a `function`, names the
// item and its index, never the array.
function walked() {
  let total = 0;
  XS.for_each((v, i) => {
    total = total + v + i;
  });
  XS.for_each(function (v) {
    total = total + v;
  });
  XS.for_each(((v) => {
    total = total + v;
  }));
  return total;
}

// F13: `reduce`'s initial value is a scalar.
function summed() {
  return XS.reduce((acc, v) => acc + v, 0);
}

// F15: an untyped function throws an Error, never a typed value.
function thrown() {
  try {
    throw new Error("no " + XS.length);
  } catch (e) {
    return e.message;
  }
}

// F25: an optional chain is its plain form: a typed array's method and
// its length.
function chained(xs       )      {
  xs?.push(4);
  return xs?.length;
}

// P2-N1: the logical assignments into an untyped local keep its type, so
// the local is typed and its stores are seen.
const YS        = [7];
function joined()      {
  let a = XS;
  a ||= YS;
  a &&= XS;
  a ??= YS;
  return a.length;
}

print_untyped(first([9]), scaled(2), unpacked(), walked(), summed());
print_untyped(thrown(), chained([1, 2]), joined());
function print_untyped(...values) {
  print_line(values.join(" "));
}
