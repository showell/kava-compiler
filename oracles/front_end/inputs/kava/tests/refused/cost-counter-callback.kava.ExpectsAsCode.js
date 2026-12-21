// refused: cost: the loop at line 6 walks `n`, and `n` is stepped inside a function, as often as it is called (line 4), so kava can't trace it to a size the claim `xs.length` names: walk a parameter or a local by name (line 6, column 3)
function f(xs       , ys       )                             {
  let n      = 0;
  xs.for_each((x) => { ++n; });
  let s      = 0;
  for (let i      = 0; i < n; ++i) s += 1;
  return s + xs.length;
}
           
                                                                                          
 
print_line(`${f([1], [2])}`);
