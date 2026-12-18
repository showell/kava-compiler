// The near misses of nested arrays: an item of a claimed array that is read
// at an index but never walked, and a literal written out in a loop's head
// walked inside a loop over the claimed array. Neither walks a row, whose
// length no claim names. Rows stored into a holder that is walked but
// whose rows are only indexed, a fresh row stored and walked, and an unclaimed
// helper that walks its parameter but no item.
function firsts(grid         )                               {
  let t      = 0;
  for (const row of grid) t += row[0];
  return t;
}

                
                                                   
 

function pairs(grid         )                               {
  let t      = 0;
  for (const row of grid) {
    const first      = 0;
    for (const d of [first, 1]) t += row[d];
  }
  return t;
}

               
                                                   
 

function stacked(grid         )                               {
  let t      = 0;
  const g2          = [];
  for (const row of grid) g2.push(row);
  for (const r of g2) t += r[0];
  const h                  = new Map();
  h.set(0, [1, 2]);
  const first = h.get(0);
  for (const c of first) t += c;
  return t;
}

                 
                                                   
 

function count(g         )      {
  let t      = 0;
  for (const r of g) t += r[0];
  return t;
}

function counted(grid         )                               {
  return count(grid);
}

                 
                                                   
 

print_line(`${firsts([[1, 2], [3, 4]])} ${pairs([[1, 2], [3, 4]])} ${stacked([[1, 2]])} ${counted([[1, 2]])}`);
