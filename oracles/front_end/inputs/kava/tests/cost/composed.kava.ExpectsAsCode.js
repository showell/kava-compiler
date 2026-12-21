// Costs compose through calls. `uniqueCount` claims linear, and its loop
// calls `seenBefore`, a helper with no claim whose `indexOf` walks the array:
// the static check refuses the call (give `seenBefore` a claim), and
// measured, the helper's work is its caller's, so the claim fails, naming
// the helper's line. `total` calls `sum`, which carries its own claim: `sum`
// is measured on its own, and its work counts in `total`'s too; the static
// check takes `sum(row)` as linear in a row's length, which it bounds by n
// alone, so `total` claims quadratic. `joined` grows a string in a loop,
// quadratic, and claims as much.
function seenBefore(xs       , i     )          {
  return xs.index_of(xs[i]) < i;
}

function uniqueCount(xs       )                             {
  let count      = 0;
  for (let i      = 0; i < xs.length; ++i) {
    if (!seenBefore(xs, i)) ++count;
  }
  return count;
}

                     
                
                                               
              
 

function sum(xs       )                             {
  let s      = 0;
  for (const x of xs) s += x;
  return s;
}

             
                                                  
 

function total(rows         )                                  {
  let t      = 0;
  for (const row of rows) t += sum(row);
  return t;
}

               
                                                      
 

function joined(words          )                                      {
  let s = "";
  for (const w of words) s += w;
  return s;
}

                
                                                 
 

print_line(`${uniqueCount([1, 2, 1, 3])} ${total([[1, 2], [3]])} ${joined(["ka", "va"])}`);
