// An inlined callee's typed integer parameter is an integer slot of its
// caller (x86/roc/Lowering.roc, `inlined_integers`): nibble's
// `step(run, divTrunc(program, place) % 4)` keeps `run` an Integer all
// through the inlined body, where it was a double. Each kept case is taken
// to its type's edge; beside them the near misses, which stay as they were:
// a `number` parameter given fractions, and one given whole numbers, which
// stays a double. x86/remarks.shale holds the facts
// (`inlined-integers.kava.facts`).
function step(run     , op     )      {
  if (run > 3) return run;
  if (op === 1 && run === 0) return 4;
  if (op === 2) return run - 1;
  if (op === 3) return run % 2;
  return run;
}

function walked(places       , program     , start     )      {
  let run      = start;
  for (const place of places) run = step(run, div_trunc(program, place) % 4);
  return run;
}

function narrow(x     , y     )      {
  return x * y - x;
}

function narrowed(n     )      {
  let total      = 0;
  for (let i      = 0; i < n; ++i) total = narrow(total, 1) + narrow(i, 2);
  return total;
}

function edge(x     )      {
  return x - 1;
}

function edges(n     , top     )      {
  let last      = 0;
  for (let i      = 0; i < n; ++i) last = edge(top - i) + edge(-top + 1);
  return last;
}

// Near misses.
function half(x        )         {
  return x / 2;
}

function halves(n     )         {
  let total         = 0.5;
  for (let i      = 0; i < n; ++i) total = half(total) + 0.25;
  return total;
}

function scaled(x        )         {
  return x * 3;
}

function wholes(n     )         {
  let total         = 0;
  for (let i      = 0; i < n; ++i) total = scaled(to_number(i)) + total;
  return total;
}

const places        = [1024, 256, 64, 16, 4, 1];
print_line(`${walked(places, 2730, 0)} ${walked(places, 4095, 3)} ${walked(places, 1365, 9)} ${walked([], 5, -2)}`);
print_line(`${narrowed(0)} ${narrowed(3)} ${narrowed(46340)}`);
print_line(`${edges(0, 9007199254740991)} ${edges(2, 9007199254740991)} ${edges(1, -9007199254740990)}`);
print_line(`${halves(0)} ${halves(3)} ${wholes(0)} ${wholes(4)}`);
