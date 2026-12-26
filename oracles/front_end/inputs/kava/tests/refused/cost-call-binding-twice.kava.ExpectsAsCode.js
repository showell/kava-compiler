// A name declared twice (a nested `g` and a top-level `g`): looked up by
// name, the call would be priced as the nested constant one.
function helper(n: i64): i64 {
  return g(n);
  function g(n: i64): i64 {
    return 0;
  }
}

function g(n: i64): i64 {
  let t: i64 = 0;
  for (let j: i64 = 0; j < n; ++j) t += 1;
  return t;
}

function main(xs: i64[]): i64 cost linear(xs.length) {
  let s: i64 = 0;
  for (let i: i64 = 0; i < xs.length; ++i) {
    s += g(xs.length) + helper(1);
  }
  return s;
}

              
                    
 
print_line(`${main([1, 2, 3])}`);
