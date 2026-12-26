function f(from: i32, to: i32): i32 requires 0 <= from && to <= from cost linear(to - from) {
  let t: i32 = 0;
  for (let i: i32 = from; i < to; ++i) ++t;
  return t;
}
           
                
 
print_line(`${f(4, 1)}`);
