// The squares challenge's solution in typed KavaScript: how many
// axis-aligned squares a map of trees holds, every square's four corners a
// tree, its side at least 1 (README.md has the rule). The map is one flat
// boolean[], row by row, with its width.

// The squares in a map of `width` columns, its cells row by row, each
// whether it is a tree. Each square is counted once, from its top side: for
// each tree at row r, column `left`, and each tree to its right in the row,
// at column `right`, the square of side right - left is there when row
// r + side holds trees at `left` and `right` too.
//
// The work is about rows × width², which is cells.length × width. kava's
// claim has one size and a degree in it, so the claim is quadratic in
// cells.length + width (README.md, "The cost claim").
function count_squares(cells           , width     )                                           {
  let count      = 0;
  const cell_count      = cells.length;
  for (let i      = 0; i < cell_count; i++) {
    if (cells[i]) {
      const row      = divTrunc(i, width);
      const left      = i % width;
      for (let right      = left + 1; right < width; right++) {
        const side      = right - left;
        if (cells[row * width + right]) {
          // The bottom corners, `side` rows down; the map holds that row when
          // its right corner is a cell.
          const bottom_left      = (row + side) * width + left;
          const bottom_right      = bottom_left + side;
          if (bottom_right < cells.length && cells[bottom_left] && cells[bottom_right]) count++;
        }
      }
    }
  }
  return count;
}

// kava/cost.shale's input: count_squares' arguments whose size,
// cells.length + width, is n. The map is the densest, every cell a tree, so
// each tree scans the rest of its row. It has 7 rows of n / 8 columns, so
// cells.length + width is 7n / 8 + n / 8 = n, and its few rows keep the
// claim tight: the work, cells.length × width, is 7n² / 64.
                       
                      
                   
                                                       
                        
 

// Two rows of three trees: two squares of side 1, and none of side 2, whose
// bottom row the map doesn't hold.
                                                                    

// A full 3 by 3 map: four squares of side 1 and one of side 2.
                                                                                      
