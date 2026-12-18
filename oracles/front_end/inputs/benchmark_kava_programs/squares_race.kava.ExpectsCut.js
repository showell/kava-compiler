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
                                                                                      
// The squares race in typed KavaScript: the program counts the squares in
// MAPS seeded maps, SIZE by SIZE at DENSITY% trees, the k-th from the seed
// SEED + k (k from 0), and prints one line, their total. Its four numbers
// are its arguments, as race.roc's are: `race MAPS SIZE DENSITY SEED`.

// A seeded map's cells, `size` by `size`, row by row: each a tree when the
// Park-Miller generator's next draw (seed * 48271 mod 2^31 - 1), mod 100, is
// under `density`. The array starts empty and grows. The seed is at least 0,
// as Roc's `U64` seed is, so every draw is too.
function seeded_cells(size     , density     , seed     )                               {
  const cells            = [];
  let draw      = seed;
  const cell_count      = size * size;
  for (let i      = 0; i < cell_count; i++) {
    draw = (draw * 48271) % 2147483647;
    cells.push(draw % 100 < density);
  }
  return cells;
}

// At 100% every draw is a tree, so a seeded 5 by 5 map is full: 30 squares.
                                                        

// The race's line: the squares in `maps` seeded maps, the k-th from the
// seed `seed + k`.
function race_line(maps     , size     , density     , seed     )                            {
  let total      = 0;
  for (let k      = 0; k < maps; k++) total += count_squares(seeded_cells(size, density, seed + k), size);
  return maps + " maps of " + size + " by " + size + " at " + density + "% trees: " + total + " squares";
}

// Two full 5 by 5 maps hold 30 squares each.
                                                                                

// Each number read whole from its argument's text, as Roc's `U64.from_str`
// reads it: a missing argument's read and `toI32` of a fraction, NaN or a
// number past an i32 trap where kava checks (its checked build, wasm), as
// Roc's read crashes; `| 0` is JavaScript's own ToInt32, which js-x86
// proves an integer from in the plain JavaScript alone. A negative number
// is no `U64`, so Roc's read crashes with its usage line; typed KavaScript
// can't throw or exit, so it prints the same line and counts nothing, and
// the race's check that the line names the maps fails it. Past the test each
// number is at least 0, which `race_line`'s `requires` asks of the seed.
const maps      = toI32(Number(process.argv[2])) | 0;
const size      = toI32(Number(process.argv[3])) | 0;
const density      = toI32(Number(process.argv[4])) | 0;
const seed      = toI32(Number(process.argv[5])) | 0;
if (0 <= maps && 0 <= size && 0 <= density && 0 <= seed) console.log(race_line(maps, size, density, seed));
else console.log("usage: race MAPS SIZE DENSITY SEED, each a number");
