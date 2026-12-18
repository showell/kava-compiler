// refused: cost: the claim's size names `xs`, a parameter of `total` with no type, and a claim measures typed parameters alone: type it by what it holds, `xs: T[]` for an array of T, or `xs: string` (line 5, column 33)
// A claim's size names `xs`, a parameter with no type: what an untyped
// value is (an array, a string, an object with a `length`) is a guess, so
// the claim is refused before any loop is judged.
function total(xs, n     )                                 {
  let s      = 0;
  for (let i      = 0; i < n; i++) s += 1;
  return s;
}

               
                                                     
 

print_line(`${total([1, 2], 2)}`);
