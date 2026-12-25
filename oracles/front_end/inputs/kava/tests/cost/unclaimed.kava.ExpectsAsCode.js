// The near miss of an unclaimed helper: `walk` has no claim and walks its
// parameter, and `main` passes it the array its claim names, so the walk is
// `xs.length`, which the claim bounds. Passing `ys` is refused
// (refused/cost-unclaimed-helper-unnamed.kava).
function walk(g: i64[]): i64 {
  let t: i64 = 0;
  for (const x of g) ++t;
  return t;
}

function main(xs: i64[], ys: i64[]): i64                        {
  return walk(xs) + ys.length;
}

              
                                                        
 

print_line(`${main([1], [2])}`);
