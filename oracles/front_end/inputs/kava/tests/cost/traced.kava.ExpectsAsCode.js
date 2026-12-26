// The near misses of the walks kava traces through: parentheses round a
// walked array or an argument, a local assigned the claimed array again, and
// a `requires` bound beside a nested function that binds another name, and a
// counter built in the body and used as a bound, fresh as any local built
// there. Each walks only what its claim names.
function total(vs: i64[]): i64 cost linear(vs.length) {
  let s: i64 = 0;
  for (const v of vs) s += v;
  return s;
}

               
                    
 

function wrapped(xs: i64[]): i64 cost linear(xs.length) {
  let s: i64 = 0;
  for (const x of (xs)) s += x;
  return s + (xs).index_of(3) + total((xs));
}

                 
                    
 

function reassigned(xs: i64[]): i64 cost linear(xs.length) {
  let zs = xs;
  zs = xs.slice(1, xs.length);
  let s: i64 = 0;
  for (const z of zs) s += z;
  return s;
}

                    
                    
 

function counted(xs: i64[]): i64 cost linear(xs.length) {
  let n: i64 = 0;
  for (const x of xs) ++n;
  let s: i64 = 0;
  for (let i: i64 = 0; i < n; ++i) s += xs[i];
  return s;
}

                 
                    
 

function scan(k: i32): i32 requires 0 <= k cost linear(k) {
  let t: i32 = 0;
  for (let i: i32 = 0; i < k; ++i) ++t;
  return t;
}

              
             
 

function rows(k: i32, n: i32): i32 requires 0 <= k && k <= n cost quadratic(n) {
  function twice(j: i32): i32 {
    return j + j;
  }
  let t: i32 = 0;
  for (let j: i32 = 0; j < n; ++j) t += scan(k);
  return twice(t);
}

              
                
 

print_line(`${wrapped([1, 2, 3])} ${reassigned([4, 5])} ${counted([6, 7])} ${scan(3)} ${rows(2, 4)}`);
