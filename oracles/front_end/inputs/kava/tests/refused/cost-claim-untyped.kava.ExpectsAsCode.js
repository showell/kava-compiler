// A claim's size names `xs`, a parameter with no type: what an untyped
// value is (an array, a string, an object with a `length`) is a guess, so
// the claim is refused before any loop is judged.
function total(xs, n: i64): i64                            {
  let s: i64 = 0;
  for (let i: i64 = 0; i < n; ++i) s += 1;
  return s;
}

               
                       
 

print_line(`${total([1, 2], 2)}`);
