// A claim's size names nothing the function takes: refused at the claim.
function total(xs: i64[]): i64 cost linear(xs.length + zz) {
  let s: i64 = 0;
  for (const x of xs) s += x;
  return s;
}

               
                    
 

print_line(`${total([1, 2])}`);
