// A module of counting functions, each claiming linear cost with its size
// generator beside it (kava/compile_scaling.shale writes the `//@ repeat`
// block n times).
//
// **IT STRESSES** the cost claims: the reader's claims and frames
// (KavaReader's `cost_claims`, closed at each function's end), the static
// rules' match of each claim to its generator (KavaRules' `reader.sizes`),
// the static cost check's walk of each claimed function's loops
// (KavaCostCheck.roc), and the typed loop inside each. A rule that matches
// each claim by scanning every generator, or every token for a claim's
// line, or that walks the whole program again for each claimed function,
// is quadratic in the claims.
//
//@ n 2
//@ bound 2.15
//@ repeat
function count_K(xs       )                             {
  let hits      = 0;
  for (const x of xs) {
    if (x > 3) hits = hits + 1;
  }
  return hits;
}

                 
                
                                             
              
 

//@ end
print_line(`${count_N([1, 5, 9])}`);
