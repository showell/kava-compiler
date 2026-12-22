function f(xs       )                             {
  const n0 = xs.length;
  const o               = { a: xs };
  let s      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    s += 1;
    if (xs.length < n0 * n0) o.a.push(0);
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
