function h(g: i64[]): i64 {
  let t: i64 = 0;
  for (const x of g) ++t;
  return t;
}
function main(xs: i64[], ys: i64[]): i64                        {
  return h(ys);
}
              
                                                        
 
print_line(`${main([1], [2])}`);
