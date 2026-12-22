function f(xs       )                             {
  const n0 = xs.length;
  const o = { push: () => { if (xs.length < n0 * n0) xs.push(0); } };
  let s      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    o.push();
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
