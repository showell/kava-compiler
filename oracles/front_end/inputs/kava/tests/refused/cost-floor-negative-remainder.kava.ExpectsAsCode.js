// refused: cost: the loop at line 7 counts from `left + 1`, which kava can't prove is at least 0, so it can run more times than its bound: count from what kava proves is at least 0: a number at least 0, an array's or a string's length, a parameter its `requires` bounds below, the counter of a loop counting up from one of these, a `+` of these, a `%` whose left side is one, or a local given one of these once and never written again (line 7, column 5)
function pairs(cells           , width     )                                           {
  let count      = 0;
  const cell_count      = cells.length;
  for (let i      = 0; i < cell_count; i++) {
    const left      = (i - 5) % width;
    for (let right      = left + 1; right < width; right++) count++;
  }
  return count;
}

               
                      
                   
                                                       
                        
 

print_line(`${pairs([true, true, true, true, true, true], 3)}`);