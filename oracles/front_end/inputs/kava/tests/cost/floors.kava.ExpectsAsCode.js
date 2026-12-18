// The near misses of the loop starts kava can't prove at least 0
// (kava/tests/refused/cost-floor-*): a counting-up counter's remainder
// plus 1, a floored parameter plus 1, a local holding a counter, a
// remainder by a negative divisor, a fraction's remainder, a chain of
// locals, a counter stepped by 2, and a down-loop's floor in a local.
function remainder(cells           , width     )                                           {
  let count      = 0;
  const cell_count      = cells.length;
  for (let i      = 0; i < cell_count; i++) {
    const left      = i % width;
    for (let right      = left + 1; right < width; right++) count++;
  }
  return count;
}

                   
                      
                   
                                                       
                        
 

function required(xs       , k     )                                             {
  let count      = 0;
  for (let j      = k + 1; j < xs.length; j++) count++;
  return count;
}

                  
                                                     
 

function held(xs       )                                {
  let count      = 0;
  const n      = xs.length;
  for (let i      = 0; i < n; i++) {
    const left      = i;
    for (let j      = left; j < n; j++) count++;
  }
  return count;
}

              
                                                  
 

function divisor(cells           , width     )                                           {
  let count      = 0;
  const cell_count      = cells.length;
  for (let i      = 0; i < cell_count; i++) {
    const left      = i % (0 - width);
    for (let right      = left + 1; right < width; right++) count++;
  }
  return count;
}

                 
                      
                   
                                                       
                        
 

function fraction(n        , x        , w        )                                        {
  let count         = 0;
  const start         = x % w;
  for (let j         = start; j < n; j++) count++;
  return count;
}

                  
                     
 

function chained(n     )                     {
  let count      = 0;
  const b      = 1;
  const a      = b + 1;
  for (let j      = a; j < n; j++) count++;
  return count;
}

                 
             
 

function stepped(n     )                        {
  let count      = 0;
  for (let i      = 0; i < n; i += 2) {
    for (let j      = i; j < n; j++) count++;
  }
  return count;
}

                 
             
 

function down(n     )                                     {
  let count      = 0;
  const low      = n % 3;
  for (let i      = n; i > low; i--) count++;
  return count;
}

              
             
 

print_line(`${remainder([true, true, true, true, true, true], 3)} ${required([1, 2, 3], 0)} ${held([1, 2, 3])}`);
print_line(`${divisor([true, true, true, true, true, true], 3)} ${fraction(4, 3, 2.5)} ${chained(4)} ${stepped(4)} ${down(5)}`);
