function spans(xs: i32[]): i32                           {
  let t: i32 = 0;
  for (const x of xs) {
    for (let i: i32 = 0; i < x; ++i) ++t;
  }
  return t;
}
               
                                 
 
print_line(`${spans([1, 2])}`);
