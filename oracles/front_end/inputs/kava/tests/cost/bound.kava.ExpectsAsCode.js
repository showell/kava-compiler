// The near misses of the cost lies kava refuses (kava/tests/refused/cost-*):
// a nested function's or a second declarator's name beside the parameter it
// would hide, loops counting down or bounded the other way round, a value in
// parentheses or through a second name or a logical assignment, a builtin's walked
// argument under a literal bound, a step and a start the function's own
// `requires` bounds, and a `requires` beside a nested function of the same
// name. Each walks only what its claim names.
function shadowed(xs       )                             {
  function inner()      {
    const xs        = [];
    return xs.length;
  }
  let s      = 0;
  for (const x of xs) s += x;
  return s + inner();
}

                  
                                                  
 

function declarators(xs       )                             {
  let a      = 0, zs = xs;
  for (const z of zs) a += z;
  return a;
}

                     
                                                  
 

function countdown(xs       )                             {
  let s      = 0;
  for (let i      = xs.length; i > 0; i--) s += i;
  for (let j      = 0; xs.length > j; j++) s += j;
  return s;
}

                   
                                                  
 

function chained(xs       )                             {
  let zs        = [];
  let a        = [];
  zs = (xs);
  a = zs;
  zs &&= xs;
  let s      = 0;
  for (const z of a) s += z;
  for (const z of zs) s += z;
  return s;
}

                 
                                                  
 

function joined(xs       )                             {
  let t      = 0;
  for (let k      = 0; k < 3; k++) {
    const ks        = [k];
    t += ks.concat(xs).length;
  }
  return t;
}

                
                                                  
 

function stepped(n     , step     )                                                  {
  let t      = 0;
  for (let i      = 0; i < n; i += step) t++;
  return t;
}

                 
                
 

function floored(n     , from     )                                                     {
  let t      = 0;
  for (let i      = from; i < n; i++) t++;
  return t;
}

                 
                
 

function scan(k     )                                     {
  let t      = 0;
  for (let i      = 0; i < k; i++) t++;
  return t;
}

              
             
 

function helper()      {
  function rows(k     , n     )                                {
    return k + n;
  }
  return rows(1, 2);
}

function rows(k     , n     )                                               {
  return scan(k);
}

              
                
 

print_line(`${shadowed([1, 2])} ${declarators([3, 4])} ${countdown([5, 6])} ${chained([7])} ${joined([8, 9])}`);
print_line(`${stepped(6, 2)} ${floored(5, 1)} ${scan(3)} ${helper()} ${rows(2, 4)}`);
