// The near misses of the third pass's cost lies (kava/tests/refused/
// cost-counter-*, cost-grows-*, cost-self-sum-*): a loop that writes its
// counter in its update alone; a loop that grows a fresh array, not the one
// it walks, and passes the walked array to a helper that keeps it; and a
// counter that adds to itself from nothing outside, an i64 grown by
// `n = n + 1`, which is a number, not a string.
function counted(xs       )                             {
  let s      = 0;
  let r      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    if (r < 1) ++r;
  }
  return s;
}

                 
                                                  
 

function first(vs       )      {
  return vs[0];
}

function copied(xs       )                             {
  const out        = [];
  let t      = 0;
  for (let i      = 0; i < xs.length; ++i) out.push(xs[i]);
  for (const x of xs) t += first(xs);
  return out.length + t;
}

                
                                                  
 

function tallied(xs       )                             {
  let n      = 0;
  for (const x of xs) n = n + 1;
  let s      = 0;
  for (let i      = 0; i < n; ++i) s += 1;
  return s;
}

                 
                                                  
 

print_line(`${counted([1, 2, 3])} ${copied([4, 5])} ${tallied([6, 7, 8])}`);
