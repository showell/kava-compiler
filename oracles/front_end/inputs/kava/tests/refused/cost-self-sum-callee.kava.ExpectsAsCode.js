// refused: cost: `scan(n)` at line 13 passes `n` for `k`, and `n` is written from its own value at line 12, so kava can't trace it to a size the claim `xs.length` names: pass a parameter or a local by name (line 13, column 10)
function scan(k     )                     {
  let t      = 0;
  for (let i      = 0; i < k; ++i) t += 1;
  return t;
}
              
             
 
function f(xs       )                             {
  let n      = xs.length;
  for (const x of xs) n = xs.length + n;
  return scan(n);
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
