// The near misses of the loop starts kava can't prove at least 0
// (kava/tests/refused/cost-floor-*): a counting-up counter's remainder
// plus 1, a floored parameter plus 1, a local holding a counter, a
// remainder by a negative divisor, a fraction's remainder, a chain of
// locals, a counter stepped by 2, and a down-loop's floor in a local.
function remainder(cells: boolean[], width: i64): i64 cost quadratic(cells.length + width) {
  let count: i64 = 0;
  const cell_count: i64 = cells.length;
  for (let i: i64 = 0; i < cell_count; ++i) {
    const left: i64 = i % width;
    for (let right: i64 = left + 1; right < width; ++right) ++count;
  }
  return count;
}

                   
                      
                   
                                                       
                        
 

function required(xs: i64[], k: i64): i64                 cost linear(xs.length) {
  let count: i64 = 0;
  for (let j: i64 = k + 1; j < xs.length; ++j) ++count;
  return count;
}

                  
                       
 

function held(xs: i64[]): i64 cost quadratic(xs.length) {
  let count: i64 = 0;
  const n: i64 = xs.length;
  for (let i: i64 = 0; i < n; ++i) {
    const left: i64 = i;
    for (let j: i64 = left; j < n; ++j) ++count;
  }
  return count;
}

              
                    
 

function divisor(cells: boolean[], width: i64): i64 cost quadratic(cells.length + width) {
  let count: i64 = 0;
  const cell_count: i64 = cells.length;
  for (let i: i64 = 0; i < cell_count; ++i) {
    const left: i64 = i % (0 - width);
    for (let right: i64 = left + 1; right < width; ++right) ++count;
  }
  return count;
}

                 
                      
                   
                                                       
                        
 

function fraction(n: number, x: number, w: number): number                 cost linear(n) {
  let count: number = 0;
  const start: number = x % w;
  for (let j: number = start; j < n; ++j) ++count;
  return count;
}

                  
                     
 

function chained(n: i64): i64 cost linear(n) {
  let count: i64 = 0;
  const b: i64 = 1;
  const a: i64 = b + 1;
  for (let j: i64 = a; j < n; ++j) ++count;
  return count;
}

                 
             
 

function stepped(n: i64): i64 cost quadratic(n) {
  let count: i64 = 0;
  for (let i: i64 = 0; i < n; i += 2) {
    for (let j: i64 = i; j < n; ++j) ++count;
  }
  return count;
}

                 
             
 

function down(n: i64): i64                 cost linear(n) {
  let count: i64 = 0;
  const low: i64 = n % 3;
  for (let i: i64 = n; i > low; --i) ++count;
  return count;
}

              
             
 

print_line(`${remainder([true, true, true, true, true, true], 3)} ${required([1, 2, 3], 0)} ${held([1, 2, 3])}`);
print_line(`${divisor([true, true, true, true, true, true], 3)} ${fraction(4, 3, 2.5)} ${chained(4)} ${stepped(4)} ${down(5)}`);
