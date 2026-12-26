// A claim measures a number by itself: `n.length` of an i64 is no size.
function total(n: i64): i64 cost linear(n.length) {
  let t: i64 = 0;
  for (let i: i64 = 0; i < n; ++i) t += 1;
  return t;
}

               
             
 

print_line(`${total(2)}`);
