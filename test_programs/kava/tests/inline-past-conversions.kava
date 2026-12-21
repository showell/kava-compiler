// A call in a loop whose argument calls one of kava's conversions
// (`divTrunc`, `toI64`) is inlined in js-x86 (x86/roc/Inlining.roc,
// `window_effect`): the walk back from the call goes past the conversion's
// name, which is declared nowhere, to the load of the function it calls.
// nibble's `step(run, divTrunc(program, place) % 4)` is one. So is a call
// of no arguments, whose load is the instruction before it. Beside them,
// the near misses, each with its remark: an argument made with a jump (a
// conditional) and a call of a parameter, whose callee the walk can't find
// (`missed:callee-not-found`), and a call of a conversion itself, which
// calls no function of the program and gets no remark.
function step(run: i64, op: i64): i64 {
  if (op === 3) return run % 2;
  return run + op;
}

function quarters(places: i64[], program: i64): i64 {
  let run: i64 = 1;
  for (const place of places) run = step(run, div_trunc(program, place) % 4);
  return run;
}

function widened(n: i32): i64 {
  let run: i64 = 0;
  for (let i: i32 = 0; i < n; ++i) run = step(run, to_i64(i) % 4);
  return run;
}

function three(): i64 {
  return 3;
}

function threes(n: i64): i64 {
  let total: i64 = 0;
  for (let i: i64 = 0; i < n; ++i) total = total + three();
  return total;
}

// Near misses.
function chosen(n: i64): i64 {
  let run: i64 = 0;
  for (let i: i64 = 0; i < n; ++i) run = step(run, i > 2 ? 1 : 2);
  return run;
}

function added(a, b) {
  return a + b;
}

function passed(f, n) {
  let run = 0;
  for (let i = 0; i < n; ++i) run = f(run, i);
  return run;
}

function divided(n: i64): i64 {
  let total: i64 = 0;
  for (let i: i64 = 1; i <= n; ++i) total = total + div_trunc(n, i);
  return total;
}

print_line(`${quarters([1024, 256, 64, 16, 4, 1], 2730)} ${quarters([64, 16, 4, 1], 255)}`);
print_line(`${widened(0)} ${widened(1)} ${widened(9)}`);
print_line(`${threes(0)} ${threes(1)} ${threes(5)}`);
print_line(`${chosen(0)} ${chosen(3)} ${chosen(6)}`);
print_untyped(passed(added, 7));
print_line(`${divided(1)} ${divided(10)}`);
function print_untyped(...values) {
  print_line(values.join(" "));
}
