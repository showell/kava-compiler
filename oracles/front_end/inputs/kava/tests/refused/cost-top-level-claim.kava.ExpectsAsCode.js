const G = [1, 2, 3];
function f() cost linear(G.length) {
  let s = 0;
  for (let i = 0; i < G.length; ++i) s += 1;
  return s;
}
           
            
 
print_line(`${f()}`);
