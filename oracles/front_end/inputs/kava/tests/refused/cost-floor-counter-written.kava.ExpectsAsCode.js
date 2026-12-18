// refused: cost: the loop at line 5 writes its counter `i` in its body, so kava can't bound its trips by the claim `cells.length + width`: write the counter in the loop's update alone (line 5, column 3)
function pairs(cells           , width     )                                           {
  let count      = 0;
  const cell_count      = cells.length;
  for (let i      = 0; i < cell_count; i++) {
    const left      = i % width;
    for (let right      = left + 1; right < width; right++) count++;
    i = i - 2;
  }
  return count;
}

               
                      
                   
                                                       
                        
 

print_line(`${pairs([true, true, true, true, true, true], 3)}`);