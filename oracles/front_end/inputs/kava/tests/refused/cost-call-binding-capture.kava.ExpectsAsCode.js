function g() { return 0; }
function apply(g) { return g(); }
function main(xs       )                             {
  const n0 = xs.length;
  let s      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) apply(grow);
  }
  return s;
  function grow() { xs.push(0); return 0; }
}

              
                    
 
print_line(`${main([1, 2, 3])}`);
