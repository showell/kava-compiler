// refused: cost: the loop at line 5 walks `n`, and `n` is written from its own value at line 7, so kava can't trace it to a size the claim `xs.length` names: walk a parameter or a local by name (line 5, column 3)
function f(xs       )                             {
  let n      = xs.length;
  let s      = 0;
  for (let i      = 0; i < n; ++i) {
    s += 1;
    if (n < xs.length * xs.length) n = n + 1;
  }
  return s;
}
           
                                                  
 
print_line(`${f([1, 2, 3])}`);
