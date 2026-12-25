// Deep ownership: owned values handed into an owned Map, Array and record,
// read in place while they are there (lent), and moved out with `take`,
// kava's method on a Map and an Array. Items that are values (a `number[]`'s,
// a string's) are shared freely; a loop's and a callback's items over an
// owned container are lent to them.
function attempt(what, run) {
  try {
    print_line(`${what} gave ${run()}`);
  } catch (e) {
    print_line(`${what} threw: ${e.message}`);
  }
}

function longest(     rows) {
  let best = 0;
  for (const row of rows) {
    if (row.length > best) best = row.length;
  }
  return best;
}

function drain(      queue) {
  const head = queue.take(0);
  return head.length;
}

function peek(m) {
  return m.take("a");
}

    const shelves: Map<string, number[]> = new Map();
    let a: number[] = [1, 2];
    let b: number[] = [3, 4, 5];
shelves.set("a",     a);
shelves.set("b",     b);
print_line(`${shelves.get("a").length} ${shelves.get("b")[2]} ${shelves.has("a")}`);
shelves.get("a").push(9);
print_line(`${shelves.get("a").join(",")}`);
const taken = shelves.take("a");
print_line(`${taken.join(",")} ${shelves.has("a")} ${shelves.size}`);
    let c: number[] = [7];
shelves.set("c",     c);
let total: i64 = 0;
for (const [key, row] of shelves) total += row.length + key.length;
print_line(`${total}`);

    const queue = [];
    let first = ["x", "y"];
    let second = ["z"];
queue.push(    first);
queue.push(    second);
print_untyped(longest(     queue), lengths_joined(     queue));
print_untyped(drain(      queue), queue.length, first_joined(     queue));

    const box = { items: [1, 2, 3], label: "box" };
let more = [4];
box.items =     more;
print_untyped(box.items.length, box.label.length);
attempt("a use after `= own`", () => more.length);

    const point: { x: number, y: number } = { x: 1, y: 2 };
const px = point.x;
    const counts: number[] = [3, 1, 2];
const smallest = counts[1];
let sum: number = 0;
for (const n of counts) sum += n;
print_line(`${px} ${smallest} ${sum}`);

    let word = "kava";
const letter = word[0];
print_untyped(letter);

attempt("a take of a lent Map", () => peek(     new Map([["a", [1]]])));
attempt("a take of an object", () => ({ k: 1 }).take("k"));
attempt("a take past the end", () => [1].take(3));

// Untyped, as `queue` is: its rows' lengths, joined, and its first row.
function lengths_joined(     rows) {
  return rows.map((row) => row.length).join(",");
}

function first_joined(     rows) {
  return rows[0].join("");
}
function print_untyped(...values) {
  print_line(values.join(" "));
}
