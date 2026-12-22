function scan(k     )                                     {
  let t      = 0;
  for (let i      = 0; i < k; ++i) ++t;
  return t;
}
              
             
 
function f(xs       , ys       )                             {
  let t      = 0;
  for (const x of xs) t += x;
  const big      = ys[0];
  if (big >= 0) t += scan(big);
  return t;
}
           
                    
 
print_line(`${f([1], [2])}`);
