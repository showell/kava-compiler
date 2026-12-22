function scan(k     )                     {
  let t      = 0;
  for (let i      = 0; i < k; ++i) t += 1;
  return t;
}
              
             
 
function f(xs       )                             {
  let n      = xs.length;
  for (const x of xs) n = xs.length + n;
  return scan(n);
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
