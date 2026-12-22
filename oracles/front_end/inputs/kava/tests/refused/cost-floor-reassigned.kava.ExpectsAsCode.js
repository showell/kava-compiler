function pairs(cells           , width     )                                           {
  let count      = 0;
  const cell_count      = cells.length;
  for (let i      = 0; i < cell_count; ++i) {
    let left      = i % width;
    left = left - 5;
    for (let right      = left; right < width; ++right) ++count;
  }
  return count;
}

               
                      
                   
                                                       
                        
 

print_line(`${pairs([true, true, true, true, true, true], 3)}`);