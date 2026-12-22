function pairs(cells           , width     )                                           {
  let count      = 0;
  const cell_count      = cells.length;
  for (let i      = 0; i < cell_count; ++i) {
    const left      = i % width;
    for (let right      = left + 1; right < width; ++right) ++count;
    i = i - 2;
  }
  return count;
}

               
                      
                   
                                                       
                        
 

print_line(`${pairs([true, true, true, true, true, true], 3)}`);