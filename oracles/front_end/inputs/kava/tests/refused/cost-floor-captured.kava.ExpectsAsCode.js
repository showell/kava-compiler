// refused: cost: the loop at line 8 counts from `left`, which kava can't prove is at least 0, so it can run more times than its bound: count from what kava proves is at least 0: a number at least 0, an array's or a string's length, a parameter its `requires` bounds below, the counter of a loop counting up from one of these, a `+` of these, a `%` whose left side is one, or a local given one of these once and never written again (line 8, column 5)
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