// A claim whose class starts the next line is read as one on a single line
// (step 5a's review: the reader takes a function's `cost` across the line
// break, and so does the tree).
function total(xs: i64[]): i64 cost
  linear(xs.length) {
  let s: i64 = 0;
  for (const x of xs) s += x;
  return s;
}

               
                    
 

print_line(`${total([1, 2])}`);
