// A claim measures an array by its length: `xs` by itself would be read
// as a number made from its items.
function total(xs: i64[]): i64                 {
  let s: i64 = 0;
  for (const x of xs) s += x;
  return s;
}

               
                    
 

print_line(`${total([1, 2])}`);
