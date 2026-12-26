function f(xs: i64[]): i64 cost linear(xs.length) {
  let s: i64 = 0;
  let r: i64 = 0;
  for (let i: i64 = 0; i < xs.length; ++i) {
    s += 1;
    if (i === xs.length - 1 && r < xs.length) { ++r; i = -1; }
  }
  return s;
}
           
                    
 
print_line(`${f([1, 2, 3])}`);
