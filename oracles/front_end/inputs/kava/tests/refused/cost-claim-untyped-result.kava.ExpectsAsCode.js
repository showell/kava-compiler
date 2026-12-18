// refused: cost: the claim's size names `xs`, a parameter of `total` with no type, and a claim measures typed parameters alone: type it by what it holds, `xs: T[]` for an array of T, or `xs: string`; give `total` its result's type too (line 4, column 20)
// An untyped measured parameter on a function with no result type: the
// fix names both, so typing the parameter meets no other refusal.
function total(xs)                        {
  let s = 0;
  for (const x of xs) s += x;
  return s;
}

               
                                                  
 

print_line(`${total([1, 2])}`);
