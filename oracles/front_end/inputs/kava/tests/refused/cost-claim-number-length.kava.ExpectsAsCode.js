// A claim measures a number by itself: `n.length` of an i64 is no size.
function total(n     )                            {
  let t      = 0;
  for (let i      = 0; i < n; ++i) t += 1;
  return t;
}

               
             
 

print_line(`${total(2)}`);
