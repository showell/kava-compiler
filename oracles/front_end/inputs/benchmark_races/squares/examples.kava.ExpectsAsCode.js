// The squares challenge's examples in typed KavaScript: the program prints
// the count of squares in each map given as an argument, one line a map,
// each map's rows apart by newlines, as squares_examples.roc does. Its expects hold
// the ten example maps to the counts the puzzle states for them.

const MAPS           = process.argv.slice(2, process.argv.length);

// A map's cells, row by row, each whether it is a tree.
function cells_of(text        )            {
  const cells            = [];
  for (let i      = 0; i < text.length; ++i) {
    const c = text.charAt(i);
    if (c === "#") cells.push(true);
    else if (c === ".") cells.push(false);
  }
  return cells;
}

// Each `#` a tree and each `.` not, newlines skipped.
       cells_of("#.\n.#").join(",") === "true,false,false,true";

// A map's width: the length of its first row.
function width_of(text        )      {
  const end      = text.indexOf("\n");
  return end < 0 ? text.length : end;
}

// The first row's length, whatever the rows after it.
       width_of("#..\n.") === 3;

// The squares in a map's text.
function squares_in(text        )      {
  return count_squares(cells_of(text), width_of(text));
}

// Example 1: the four corners of a 5 by 5 map, one square.
       squares_in("#...#\n.....\n.....\n.....\n#...#") === 1;

// Example 2: one square of side 3, off the edges.
       squares_in(".#..#\n.....\n.....\n.#..#\n.....") === 1;

// Example 3: one square of side 1.
       squares_in(".....\n.....\n.##..\n.##..\n.....") === 1;

// Example 4: a crowded map, 15 trees, with one square.
       squares_in("#.###\n.##.#\n##.##\n.#.#.\n.##.#") === 1;

// Example 5: an outer square and an inner one, two squares.
       squares_in("#..#\n.##.\n.##.\n#..#") === 2;

// Example 6: a square of side 4 and one of side 2 in its corner.
       squares_in("#...#\n.....\n..#.#\n.....\n#.#.#") === 2;

// Example 7: two squares of side 4, apart by 2 columns and 2 rows.
       squares_in("#...#..\n.......\n..#...#\n.......\n#...#..\n.......\n..#...#") === 2;

// Example 8: two squares of side 1.
       squares_in(".##..\n.##.#\n.....\n#.##.\n..##.") === 2;

// Example 9: nine trees, four squares of side 2 and one of side 4; the
// tilted square of the four midpoints doesn't count.
       squares_in("#.#.#\n.....\n#.#.#\n.....\n#.#.#") === 5;

// Example 10: a full 5 by 5 map, 16 + 9 + 4 + 1 squares of sides 1 to 4.
       squares_in("#####\n#####\n#####\n#####\n#####") === 30;

for (const map of MAPS) print_line(`${squares_in(map)}`);
