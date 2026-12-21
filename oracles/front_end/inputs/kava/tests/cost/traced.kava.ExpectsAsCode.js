// The near misses of the walks kava traces through: parentheses round a
// walked array or an argument, a local assigned the claimed array again, and
// a `requires` bound beside a nested function that binds another name, and a
// counter built in the body and used as a bound, fresh as any local built
// there. Each walks only what its claim names.
function total(vs       )                             {
  let s      = 0;
  for (const v of vs) s += v;
  return s;
}

               
                                                  
 

function wrapped(xs       )                             {
  let s      = 0;
  for (const x of (xs)) s += x;
  return s + (xs).index_of(3) + total((xs));
}

                 
                                                  
 

function reassigned(xs       )                             {
  let zs = xs;
  zs = xs.slice(1, xs.length);
  let s      = 0;
  for (const z of zs) s += z;
  return s;
}

                    
                                                  
 

function counted(xs       )                             {
  let n      = 0;
  for (const x of xs) ++n;
  let s      = 0;
  for (let i      = 0; i < n; ++i) s += xs[i];
  return s;
}

                 
                                                  
 

function scan(k     )                                     {
  let t      = 0;
  for (let i      = 0; i < k; ++i) ++t;
  return t;
}

              
             
 

function rows(k     , n     )                                                  {
  function twice(j     )      {
    return j + j;
  }
  let t      = 0;
  for (let j      = 0; j < n; ++j) t += scan(k);
  return twice(t);
}

              
                
 

print_line(`${wrapped([1, 2, 3])} ${reassigned([4, 5])} ${counted([6, 7])} ${scan(3)} ${rows(2, 4)}`);
