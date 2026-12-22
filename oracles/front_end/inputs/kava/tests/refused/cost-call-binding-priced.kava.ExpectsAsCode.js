function g(a) { return 0; }
function work(n) { let t = 0; for (let j = 0; j < n; ++j) t += 1; return t; }
function apply(g, a) { return g(a); }
function main(xs       )                             {
  let s      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    apply(work, xs.length); s += 1;
  }
  return s;
}

              
                    
 
print_line(`${main([1, 2, 3])}`);
