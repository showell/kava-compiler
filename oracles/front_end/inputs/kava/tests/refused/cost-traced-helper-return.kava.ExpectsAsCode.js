// refused: cost: the loop at line 6 walks `zs.length`, and `zs` is given a value at line 4 whose size kava can't trace, so kava can't trace it to a size the claim `xs.length` names: walk a parameter or a local by name (line 6, column 3)
function id(a       )        { return a; }
function f(xs       , ys       )                             {
  const zs = id(ys);
  let s      = 0;
  for (const z of zs) s += z;
  return s + xs.length;
}
           
                                                                                          
 
print_line(`${f([1], [2])}`);
