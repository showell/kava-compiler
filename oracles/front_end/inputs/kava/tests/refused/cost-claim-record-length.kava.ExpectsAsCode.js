// A record's `length` field is no size: a claim measures an array's or a
// string's length, or a number.
function total(r                 )                            {
  let s      = 0;
  for (let i      = 0; i < r.length; ++i) s += i;
  return s;
}

               
                         
 

print_line(`${total({ length: 3 })}`);
