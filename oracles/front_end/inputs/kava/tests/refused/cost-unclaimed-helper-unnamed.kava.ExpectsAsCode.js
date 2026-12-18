// refused: cost: `h` at line 8, which has no cost claim, walks `ys`, its size `ys.length`, which the claim's size `xs.length` doesn't name, so nothing bounds it by n: claim `cost linear(xs.length + ys.length)` (line 8, column 10)
function h(g       )      {
  let t      = 0;
  for (const x of g) t++;
  return t;
}
function main(xs       , ys       )                             {
  return h(ys);
}
              
                                                                                  
 
print_line(`${main([1], [2])}`);
