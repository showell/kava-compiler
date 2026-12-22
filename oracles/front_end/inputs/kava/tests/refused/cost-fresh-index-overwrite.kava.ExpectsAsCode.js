function f(xs       )                             {
  // An honest overwrite kava can't prove below the length: fresh.kava's
  // `overwritten` loops over `out.length` instead.
  const out        = [];
  for (let i      = 0; i < xs.length; ++i) out.push(0);
  for (let r      = 0; r < 2; ++r) {
    for (let i      = 0; i < xs.length; ++i) out[i] = out[i] + r;
  }
  let t      = 0;
  for (const v of out) t += v;
  return t;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
