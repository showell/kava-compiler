function g(a) { return a.length; }
function growTop(a) { a.push(0); return 0; }
function apply({ g }, a) { return g(a); }
function main(xs: i64[]): i64 cost linear(xs.length) {
  const n0 = xs.length;
  let s: i64 = 0;
  for (let i: i64 = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) apply({ g: growTop }, 0);
  }
  return s;
}

              
                    
 
print_line(`${main([1, 2, 3])}`);
