// Fresh values grown at most once a trip of one loop are at most n, so
// walking them keeps the claim: the near misses of the refused
// cost-fresh-*.kava tests, which grow theirs past n. Each is small and
// linear in what it measures, so the gate stays cheap.

// Grown in one loop, walked in a loop round a walk (near cost-fresh-nested
// and cost-fresh-nested-sort, which grow `ys` in nested loops).
function pairs(xs       )                             {
  const ys        = [];
  for (const a of xs) ys.push(a + 1);
  let t      = 0;
  for (let i      = 0; i < 3; ++i) {
    for (const y of ys) t += i + y;
  }
  return t;
}
               
                                                  
 

// A row made fresh on each pass, so only the inner loop grows it, and
// walked: a fresh array is taken as n long, so the walk is n a pass.
function rows(xs       )                                {
  let t      = 0;
  const one      = 1;
  for (const a of xs) {
    const row        = [];
    for (const b of [one, 2, 3]) row.push(a + b);
    for (const r of row) t += r;
  }
  return t;
}
              
                                                  
 

// A counter stepped by `++` in one loop is sized by that loop (near
// cost-fresh-self-counter, `n = n + 1` in nested loops).
function counted(xs       )                             {
  let n      = 0;
  for (const a of xs) ++n;
  let t      = 0;
  for (let i      = 0; i < n; ++i) t += i;
  return t;
}
                 
                                                  
 

// Written from itself once, outside any loop (near cost-fresh-self-concat),
// and grown by a push in a loop, not a callback (near
// cost-fresh-callback-push).
function joined(xs       )                             {
  let ys        = [];
  for (const a of xs) ys.push(a);
  ys = ys.concat(ys);
  let t      = 0;
  for (const y of ys) t += y;
  return t;
}
                
                                                  
 

// A buffer declared once and reset to `[]` as its loop body's first
// statement, so only the inner loop grows it; walked as `rows` walks
// its row.
function reset(xs       )                                {
  let buf        = [];
  let t      = 0;
  const one      = 1;
  for (const a of xs) {
    buf = [];
    for (const b of [one, 2, 3]) buf.push(a + b);
    for (const v of buf) t += v;
  }
  return t;
}
               
                                                  
 

// Overwritten by index below its length, in nested loops (near
// cost-fresh-index-overwrite and cost-fresh-index-sparse).
function overwritten(xs       )                             {
  const out        = [];
  for (const x of xs) out.push(0);
  for (let r      = 0; r < 2; ++r) {
    for (let i      = 0; i < out.length; ++i) out[i] = out[i] + r;
  }
  let t      = 0;
  for (const v of out) t += v;
  return t;
}
                     
                                                  
 

// Grown once a trip of one loop, one value a push, and read through an
// alias that grows nothing (near cost-fresh-alias-push).
function spread(xs       )                             {
  const b        = [];
  for (const x of xs) b.push(x);
  const a = b;
  let t      = 0;
  for (const v of a) t += v;
  return t;
}
                
                                                  
 

// Read in a callback as a receiver alone (near cost-fresh-captured).
function looked_up(xs       )                             {
  const b        = [];
  for (const x of xs) b.push(x);
  xs.map((x) => b.length);
  let t      = 0;
  for (const v of b) t += v;
  return t;
}
                   
                                                  
 

print_line(`${pairs([1, 2, 3])}`);
print_line(`${rows([1, 2, 3])}`);
print_line(`${counted([1, 2, 3])}`);
print_line(`${joined([1, 2, 3])}`);
print_line(`${reset([1, 2, 3])}`);
print_line(`${overwritten([1, 2, 3])}`);
print_line(`${spread([1, 2, 3])}`);
print_line(`${looked_up([1, 2, 3])}`);
