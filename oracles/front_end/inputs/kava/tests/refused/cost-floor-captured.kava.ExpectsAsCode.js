function pairs(cells           , width     )                                           {
  let count      = 0;
  const cell_count      = cells.length;
  for (let i      = 0; i < cell_count; ++i) {
    let left      = i % width;
    const lower = ()      => { left = 0 - width; return left; };
    for (let right      = left; right < width; ++right) ++count;
    count += lower();
  }
  return count;
}

               
                      
                   
                                                       
                        
 

print_line(`${pairs([true, true, true, true, true, true], 3)}`);