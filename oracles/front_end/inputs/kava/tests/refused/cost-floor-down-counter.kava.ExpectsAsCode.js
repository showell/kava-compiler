function pairs(cells           , width     )                                           {
  let count      = 0;
  const cell_count      = cells.length;
  for (let i      = cell_count - 1; i >= 0; --i) {
    const left      = i % width;
    for (let right      = left + 1; right < width; ++right) ++count;
  }
  return count;
}

               
                      
                   
                                                       
                        
 

print_line(`${pairs([true, true, true, true, true, true], 3)}`);