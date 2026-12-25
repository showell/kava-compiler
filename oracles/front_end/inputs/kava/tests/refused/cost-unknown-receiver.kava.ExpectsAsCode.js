const box = { push: (v) => 0 };
function f(xs: i64[]): i64                        {
  let s: i64 = 0;
  for (const x of xs) { box.push(x); ++s; }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
