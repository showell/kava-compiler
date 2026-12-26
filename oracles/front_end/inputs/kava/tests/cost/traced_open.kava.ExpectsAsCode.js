// The near misses of the sizes kava traces through a local's value and a
// counter, and of a claim's size: a copy walks its source, a choice either
// branch, half a length is at most the length, a counter stepped in one
// loop counts to that loop's size, a `requires` that bounds a difference
// makes it a size, walked by a loop or a slice from its smaller name to its
// larger, and an array written out is as long as its items' sizes (an element read of
// one that reaches a parameter is refused, and an item of one walked in a
// loop's head is as long as its items), and a binary search's gap runs from
// `lo`'s first value to `hi`'s, a length the claim names, and a binary search's `while` halves its gap.
function copied(xs: i64[]): i64 cost linear(xs.length) {
  const zs: i64[] = [...xs];
  let s: i64 = 0;
  for (const z of zs) s += z;
  return s;
}

                
                    
 

function chosen(xs: i64[], ys: i64[]): i64 cost linear(xs.length + ys.length) {
  const zs = xs.length > ys.length ? xs : ys;
  let s: i64 = 0;
  for (const z of zs) s += z;
  return s;
}

                
                                      
 

function halved(xs: i64[]): i64 cost linear(xs.length) {
  const half = div_trunc(xs.length, 2);
  let s: i64 = 0;
  for (let i: i64 = 0; i < half; ++i) s += xs[i];
  return s;
}

                
                    
 

function counted(xs: i64[]): i64 cost linear(xs.length) {
  let n: i64 = 0;
  for (let i: i64 = 0; i < xs.length; ++i) ++n;
  let s: i64 = 0;
  for (let j: i64 = 0; j < n; ++j) s += xs[j];
  return s;
}

                 
                    
 

function span(from: i32, to: i32): i32 requires 0 <= from && from <= to cost linear(to - from) {
  let t: i32 = 0;
  for (let i: i32 = from; i < to; ++i) ++t;
  return t;
}

              
                
 

function sliced(xs: i32[], from: i32, to: i32): i32 requires 0 <= from && from <= to cost linear(to - from) {
  const ys: i32[] = xs.slice(from, to);
  return to_i32(ys.length);
}

                
                          
 

function boxed(xs: i64[]): i64 cost linear(xs.length) {
  const box: i64[] = [xs.length];
  let s: i64 = 0;
  for (const b of box) s += b;
  return s;
}

               
                    
 

function listed(xs: i64[]): i64 cost linear(xs.length) {
  let s: i64 = 0;
  for (const k of [xs.length]) {
    for (let i: i64 = 0; i < k; ++i) s += xs[i];
  }
  return s;
}

                
                    
 

function searched(xs: i64[]): i64 cost logarithmic(xs.length) {
  let lo: i64 = 0;
  let hi: i64 = xs.length;
  while (lo < hi) {
    const mid = div_trunc(lo + hi + 1, 2);
    if (mid > 0) lo = mid; else hi = mid - 1;
  }
  return lo;
}

                  
                    
 

print_line(`${searched([1, 2])} ${listed([1, 2])} ${boxed([1, 2])} ${copied([1, 2])} ${chosen([1], [2, 3])} ${halved([4, 5, 6])} ${counted([7, 8])} ${span(1, 4)} ${sliced([1, 2, 3], 1, 2)}`);
