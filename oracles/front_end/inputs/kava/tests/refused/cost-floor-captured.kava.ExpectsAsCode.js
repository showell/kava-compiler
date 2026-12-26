function pairs(cells: boolean[], width: i64): i64 cost quadratic(cells.length + width) {
  let count: i64 = 0;
  const cell_count: i64 = cells.length;
  for (let i: i64 = 0; i < cell_count; ++i) {
    let left: i64 = i % width;
    const lower = (): i64 => { left = 0 - width; return left; };
    for (let right: i64 = left; right < width; ++right) ++count;
    count += lower();
  }
  return count;
}

               
                      
                   
                                                       
                        
 

print_line(`${pairs([true, true, true, true, true, true], 3)}`);