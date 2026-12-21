// refused: cost: the loop at line 7 walks `n`, and `m` is written from its own value at line 5, so kava can't trace it to a size the claim `xs.length` names: walk a parameter or a local by name (line 7, column 3)
function f(xs       )                             {
  let n      = xs.length;
  let m      = xs.length;
  for (const x of xs) { m = n + xs.length; n = m; }
  let s      = 0;
  for (let i      = 0; i < n; ++i) s += 1;
  return s;
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
