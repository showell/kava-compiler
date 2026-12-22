const box = { push: (v) => 0 };
function f(xs       )                             {
  let s      = 0;
  for (const x of xs) { box.push(x); ++s; }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
