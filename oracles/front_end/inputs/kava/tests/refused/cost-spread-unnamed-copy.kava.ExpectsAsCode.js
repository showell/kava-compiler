function main(xs: i64[], ys: i64[]): i64                        {
  const c: i64[] = [...ys];
  return c.length + xs.length;
}

              
                              
 
print_line(`${main([1, 2, 3], [4])}`);
