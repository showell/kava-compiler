function pairs(cells: boolean[], width: i64): i64                                      {
  let count: i64 = 0;
  const cell_count: i64 = cells.length;
  for (let i: i64 = 0; i < cell_count; ++i) {
    const left: i64 = i % width;
    for (let right: i64 = left + 1; right < width; ++right) ++count;
    i = i - 2;
  }
  return count;
}

               
                      
                   
                                                       
                        
 

print_line(`${pairs([true, true, true, true, true, true], 3)}`);