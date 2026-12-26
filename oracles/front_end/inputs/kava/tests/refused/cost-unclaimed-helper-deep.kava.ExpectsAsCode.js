function k(g: i64[]): i64 {
  let t: i64 = 0;
  for (const x of g) ++t;
  return t;
}
function h(a: i64[], b: i64[]): i64 {
  return k(b);
}
function main(xs: i64[], ys: i64[]): i64 cost linear(xs.length) {
  return h(xs, ys);
}
              
                                                        
 
print_line(`${main([1], [2])}`);
