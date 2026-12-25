// The near miss of refused/cost-call-binding-twice.kava: the nested
// function and the top-level one have names of their own.
function helper(n: i64): i64 {
  return h(n);
  function h(n: i64): i64 {
    return 0;
  }
}

function g(n: i64): i64 {
  return n + 1;
}

function main(xs: i64[]): i64                        {
  let s: i64 = 0;
  for (let i: i64 = 0; i < xs.length; ++i) {
    s += g(xs.length) + helper(1);
  }
  return s;
}

              
                    
 
print_line(`${main([1, 2, 3])}`);
