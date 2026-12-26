function spans(ps: string[]): i64 cost quadratic(ps.length) {
  let t: i64 = 0;
  for (const [a, b] of ps) {
    for (const c of a) ++t;
  }
  return t;
}
               
                                    
 
print_line(`${spans(["ab"])}`);
