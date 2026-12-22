function g(a) { return a.length; }
function growTop(a) { a.push(0); return 0; }
function apply({ g }, a) { return g(a); }
function main(xs       )                             {
  const n0 = xs.length;
  let s      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) apply({ g: growTop }, 0);
  }
  return s;
}

              
                    
 
print_line(`${main([1, 2, 3])}`);
