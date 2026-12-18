// Claims the static check proves, through calls and counted loops, each
// measured too. `isVowel` has no claim, and is constant: its `includes`
// walks a string written out in place, so `vowels` may call it once a
// character. `firstThree` loops a counted three times, and so is constant.
// `weighted` calls `sum`, claimed linear, inside a loop over n: quadratic, as
// claimed.
function isVowel(c        )          {
  return "aeiou".includes(c);
}

function vowels(s        )                            {
  let count      = 0;
  for (const c of s) {
    if (isVowel(c)) count++;
  }
  return count;
}

                
             
                                                 
             
 

function firstThree(xs       )                    {
  let t      = 0;
  for (let i      = 0; i < 3; i++) t += xs[i];
  return t;
}

                    
                                                  
 

function sum(xs       )                             {
  let s      = 0;
  for (const x of xs) s += x;
  return s;
}

             
                                                  
 

function weighted(xs       )                                {
  let count      = 0;
  for (const x of xs) count += x * sum(xs);
  return count;
}

                  
                                                      
 

print_line(`${vowels("javascript")} ${firstThree([4, 5, 6, 7])} ${sum([1, 2])} ${weighted([1, 2, 3])}`);
