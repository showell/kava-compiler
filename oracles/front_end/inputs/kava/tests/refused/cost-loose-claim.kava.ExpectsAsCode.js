// refused: cost: `dedupe` claims quadratic(xs.length), but kava proves it runs in linear(xs.length): claim `cost linear(xs.length)` (line 5, column 41)
// A claim is exact, not an upper bound: the sketch's good dedupe, a Set's
// `has` and `add` in one loop, claimed quadratic. kava/tests/cost/dedupe.kava
// is the same function claimed linear, which holds.
function dedupe(xs          )                                     {
  const seen              = new Set();
  const out           = [];
  for (const x of xs) {
    if (!seen.has(x)) { seen.add(x); out.push(x); }
  }
  return out;
}

// n words, every second one a repeat of the one before it.
                
                
                                                               
              
 

print_line(dedupe(["kava", "java", "kava", "roc"]).join(","));
