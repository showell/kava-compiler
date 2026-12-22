// A name declared twice (a nested `g` and a top-level `g`): looked up by
// name, the call would be priced as the nested constant one.
function helper(n     )      {
  return g(n);
  function g(n     )      {
    return 0;
  }
}

function g(n     )      {
  let t      = 0;
  for (let j      = 0; j < n; ++j) t += 1;
  return t;
}

function main(xs       )                             {
  let s      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += g(xs.length) + helper(1);
  }
  return s;
}

              
                    
 
print_line(`${main([1, 2, 3])}`);
