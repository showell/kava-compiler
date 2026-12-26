// A literal word in a size, `null` here, names no parameter (step 5a's
// review: the tree reads `true`, `false`, `null` and `undefined` as the
// words the text reads, not as values).
function total(xs: i64[]): i64 cost linear(xs.length + null) {
  let s: i64 = 0;
  for (const x of xs) s += x;
  return s;
}

               
                    
 

print_line(`${total([1, 2])}`);
