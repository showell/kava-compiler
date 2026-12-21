// refused: cost: the loop at line 9 walks `n`, and `n` is stepped inside nested loops, whose sizes multiply (line 5), so kava can't trace it to a size the claim `xs.length` names: walk a parameter or a local by name (line 9, column 5)
function f(xs       , ys       )                                {
  let n      = 0;
  for (const x of xs) {
    for (const y of xs) ++n;
  }
  let s      = 0;
  for (const x of xs) {
    for (let i      = 0; i < n; ++i) s += 1;
  }
  return s;
}
           
                                                                                          
 
print_line(`${f([1], [2])}`);
