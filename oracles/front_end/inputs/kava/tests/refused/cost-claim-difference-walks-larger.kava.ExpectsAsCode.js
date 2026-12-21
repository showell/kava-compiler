// refused: cost: the loop at line 4 walks `to`, which the claim's size `to - from` doesn't name, so nothing bounds it by n: claim `cost linear(to - from + to)` (line 4, column 3)
function f(from     , to     )                                                              {
  let t      = 0;
  for (let i      = 0; i < to; ++i) ++t;
  return t;
}
           
                
 
print_line(`${f(1, 4)}`);
