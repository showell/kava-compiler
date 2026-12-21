// The near misses of the sizes kava traces through a local's value and a
// counter, and of a claim's size: a copy walks its source, a choice either
// branch, half a length is at most the length, a counter stepped in one
// loop counts to that loop's size, a `requires` that bounds a difference
// makes it a size, walked by a loop or a slice from its smaller name to its
// larger, and an array written out is as long as its items' sizes (an element read of
// one that reaches a parameter is refused, and an item of one walked in a
// loop's head is as long as its items), and a binary search's gap runs from
// `lo`'s first value to `hi`'s, a length the claim names, and a binary search's `while` halves its gap.
function copied(xs       )                             {
  const zs        = [...xs];
  let s      = 0;
  for (const z of zs) s += z;
  return s;
}

                
                                                  
 

function chosen(xs       , ys       )                                         {
  const zs = xs.length > ys.length ? xs : ys;
  let s      = 0;
  for (const z of zs) s += z;
  return s;
}

                
                                                                                                  
 

function halved(xs       )                             {
  const half = div_trunc(xs.length, 2);
  let s      = 0;
  for (let i      = 0; i < half; ++i) s += xs[i];
  return s;
}

                
                                                  
 

function counted(xs       )                             {
  let n      = 0;
  for (let i      = 0; i < xs.length; ++i) ++n;
  let s      = 0;
  for (let j      = 0; j < n; ++j) s += xs[j];
  return s;
}

                 
                                                  
 

function span(from     , to     )                                                              {
  let t      = 0;
  for (let i      = from; i < to; ++i) ++t;
  return t;
}

              
                
 

function sliced(xs       , from     , to     )                                                              {
  const ys        = xs.slice(from, to);
  return to_i32(ys.length);
}

                
                                                        
 

function boxed(xs       )                             {
  const box        = [xs.length];
  let s      = 0;
  for (const b of box) s += b;
  return s;
}

               
                                                  
 

function listed(xs       )                             {
  let s      = 0;
  for (const k of [xs.length]) {
    for (let i      = 0; i < k; ++i) s += xs[i];
  }
  return s;
}

                
                                                  
 

function searched(xs       )                                  {
  let lo      = 0;
  let hi      = xs.length;
  while (lo < hi) {
    const mid = div_trunc(lo + hi + 1, 2);
    if (mid > 0) lo = mid; else hi = mid - 1;
  }
  return lo;
}

                  
                                                  
 

print_line(`${searched([1, 2])} ${listed([1, 2])} ${boxed([1, 2])} ${copied([1, 2])} ${chosen([1], [2, 3])} ${halved([4, 5, 6])} ${counted([7, 8])} ${span(1, 4)} ${sliced([1, 2, 3], 1, 2)}`);
