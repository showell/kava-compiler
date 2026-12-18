// Arrays of arrays: a grid built row by row, a literal of rows, read and
// written two deep, walked by nested `for ... of`, and an array of objects
// that hold arrays of objects.
//
// Typed, an item read `g[k]` of an array of arrays or records is refused
// until range proofs come, so `row` and `tree` find the item by a walk.
function grid(rows     , cols     )          {
  const g          = [];
  for (let r      = 0; r < rows; r++) {
    const row        = [];
    for (let c      = 0; c < cols; c++) row.push(r * cols + c);
    g.push(row);
  }
  return g;
}

function row(g         , k     )        {
  let i      = 0;
  for (const r of g) {
    if (i === k) return r;
    i++;
  }
  return [];
}

function words(g            , k     )           {
  let i      = 0;
  for (const r of g) {
    if (i === k) return r;
    i++;
  }
  return [];
}

function tree(ts                                    , k     )                                   {
  let i      = 0;
  for (const t of ts) {
    if (i === k) return t;
    i++;
  }
  return { id: 0, kids: [] };
}

function kid(ks               , k     )              {
  let i      = 0;
  for (const t of ks) {
    if (i === k) return t;
    i++;
  }
  return { id: 0 };
}

const g          = grid(4, 5);
row(g, 2)[3] = -1;
let s      = 0;
for (const r of g) {
  for (const x of r) s = s + x;
}
print_line(`${g.length} ${row(g, 3).length} ${row(g, 2)[3]} ${row(g, 3)[4]} ${s}`);
const rows          = [[1, 2], [3], []];
row(rows, 2).push(4);
rows.push([5, 6, 7]);
print_line(`${rows.length} ${row(rows, 2)[0]} ${row(rows, 3)[2]}`);
const names             = [["a", "b"], ["c"]];
words(names, 1).push("d");
print_line(words(names, 1)[1] + words(names, 0)[0]);
const trees                                     = [];
for (let i      = 0; i < 3; i++) {
  const kids                = [];
  for (let k      = 0; k <= i; k++) kids.push({ id: i * 10 + k });
  trees.push({ id: i, kids: kids });
}
let ids      = 0;
for (const t of trees) {
  for (const k of t.kids) ids = ids + k.id + t.id;
}
print_line(`${trees.length} ${tree(trees, 2).kids.length} ${kid(tree(trees, 2).kids, 2).id} ${ids}`);
