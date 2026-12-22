function spans(xs       )                                {
  let t      = 0;
  for (const x of xs) {
    for (let i      = 0; i < x; ++i) ++t;
  }
  return t;
}
               
                                 
 
print_line(`${spans([1, 2])}`);
