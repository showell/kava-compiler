// refused: cost: an array's `length` is written at line 2, so nothing bounds the size it sets by the claim: make a new array instead, `xs.slice(0, k)` (line 2, column 54)
function setlen(a                 , k     )      { a.length = k; return 0; }
function main(xs       , k     , rs                 )                             {
  setlen(rs, k);
  let c      = 0;
  for (let i      = 0; i < xs.length; ++i) ++c;
  return c;
}

              
                                                                    
 
print_line(`${main([1, 2, 3], 2, { length: 0 })}`);
