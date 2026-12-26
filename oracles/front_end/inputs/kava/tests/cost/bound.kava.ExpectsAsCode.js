// The near misses of the cost lies kava refuses (kava/tests/refused/cost-*):
// a nested function's or a second declarator's name beside the parameter it
// would hide, loops counting down or bounded the other way round, a value in
// parentheses or through a second name or a logical assignment, a builtin's walked
// argument under a literal bound, a step and a start the function's own
// `requires` bounds, and a `requires` beside a nested function of the same
// name. Each walks only what its claim names.
function shadowed(xs: i64[]): i64 cost linear(xs.length) {
  function inner(): i64 {
    const xs: i64[] = [];
    return xs.length;
  }
  let s: i64 = 0;
  for (const x of xs) s += x;
  return s + inner();
}

                  
                    
 

function declarators(xs: i64[]): i64 cost linear(xs.length) {
  let a: i64 = 0, zs = xs;
  for (const z of zs) a += z;
  return a;
}

                     
                    
 

function countdown(xs: i64[]): i64 cost linear(xs.length) {
  let s: i64 = 0;
  for (let i: i64 = xs.length; i > 0; --i) s += i;
  for (let j: i64 = 0; xs.length > j; ++j) s += j;
  return s;
}

                   
                    
 

function chained(xs: i64[]): i64 cost linear(xs.length) {
  let zs: i64[] = [];
  let a: i64[] = [];
  zs = (xs);
  a = zs;
  zs &&= xs;
  let s: i64 = 0;
  for (const z of a) s += z;
  for (const z of zs) s += z;
  return s;
}

                 
                    
 

function joined(xs: i64[]): i64 cost linear(xs.length) {
  let t: i64 = 0;
  for (let k: i64 = 0; k < 3; ++k) {
    const ks: i64[] = [k];
    t += ks.concat(xs).length;
  }
  return t;
}

                
                    
 

function stepped(n: i32, step: i32): i32 requires 0 <= n && step >= 1 cost linear(n) {
  let t: i32 = 0;
  for (let i: i32 = 0; i < n; i += step) ++t;
  return t;
}

                 
                
 

function floored(n: i32, from: i32): i32 requires 0 <= from && from <= n cost linear(n) {
  let t: i32 = 0;
  for (let i: i32 = from; i < n; ++i) ++t;
  return t;
}

                 
                
 

function scan(k: i32): i32 requires 0 <= k cost linear(k) {
  let t: i32 = 0;
  for (let i: i32 = 0; i < k; ++i) ++t;
  return t;
}

              
             
 

function helper(): i32 {
  function rows(k: i32, n: i32): i32 requires 0 <= k && k <= n {
    return k + n;
  }
  return rows(1, 2);
}

function rows(k: i32, n: i32): i32 requires 0 <= k && k <= n cost linear(n) {
  return scan(k);
}

              
                
 

print_line(`${shadowed([1, 2])} ${declarators([3, 4])} ${countdown([5, 6])} ${chained([7])} ${joined([8, 9])}`);
print_line(`${stepped(6, 2)} ${floored(5, 1)} ${scan(3)} ${helper()} ${rows(2, 4)}`);
