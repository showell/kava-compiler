// refused: cost: an array's `length` is written at line 4, so nothing bounds the size it sets by the claim: make a new array instead, `xs.slice(0, k)` (line 4, column 6)
function main(xs       , k     , rs                 )                             {
  const zs = rs;
  zs.length = k;
  let c      = 0;
  for (const x of xs) c++;
  return c;
}

              
                                                                    
 
print_line(`${main([1, 2, 3], 2, { length: 0 })}`);
