function f(from: i32, to: i32): i32 requires 0 <= from && from <= to cost linear(to - from) {
  let t: i32 = 0;
  for (let i: i32 = 0; i < to; ++i) ++t;
  return t;
}
           
                
 
print_line(`${f(1, 4)}`);
