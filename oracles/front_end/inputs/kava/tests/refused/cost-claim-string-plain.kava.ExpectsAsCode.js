// A claim measures a string by its length, never by itself.
function total(s: string): i64                {
  let t: i64 = 0;
  for (let i: i64 = 0; i < s.length; ++i) t += 1;
  return t;
}

               
                         
 

print_line(`${total("ab")}`);
