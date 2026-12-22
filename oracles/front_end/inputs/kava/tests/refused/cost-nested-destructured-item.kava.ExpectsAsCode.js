function spans(ps          )                                {
  let t      = 0;
  for (const [a, b] of ps) {
    for (const c of a) ++t;
  }
  return t;
}
               
                                    
 
print_line(`${spans(["ab"])}`);
