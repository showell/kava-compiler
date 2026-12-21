// Arrays of objects of one shape: made empty and pushed to, a literal of
// them, read by index and walked, written in place, passed to functions and
// returned, nested in an object, and grown past their first room.
//
// Typed, an item read `ps[k]` of an array of records is refused until range
// proofs come, so `at` finds the item by a walk.
function point(x        , y        )                           {
  return { x: x, y: y };
}

function moved(p                          , d        )                           {
  return { x: p.x + d, y: p.y - d };
}

function total(ps                            )         {
  let s         = 0;
  for (const p of ps) s = s + p.x * 10 + p.y;
  return s;
}

function shifted(ps                            , d        )                             {
  const out                             = [];
  for (const p of ps) out.push(moved(p, d));
  return out;
}

function at(ps                            , k     )                           {
  let i      = 0;
  for (const p of ps) {
    if (i === k) return p;
    ++i;
  }
  return { x: 0, y: 0 };
}

const ps                             = [];
for (let i      = 0; i < 11; ++i) ps.push(point(to_number(i), to_number(i * i)));
print_line(`${ps.length} ${at(ps, 0).x} ${at(ps, 10).y} ${total(ps)}`);
ps[3] = point(-1, -2);
ps[ps.length] = point(100, 200);
print_line(`${ps.length} ${at(ps, 3).x} ${at(ps, 3).y} ${at(ps, 11).x} ${total(ps)}`);
const qs                             = shifted(ps, 0.5);
print_line(`${qs.length} ${at(qs, 11).x} ${at(qs, 11).y} ${total(qs)}`);
const pair                             = [point(1, 2), point(3, 4)];
at(pair, 0).x = 9;
print_line(`${at(pair, 0).x} ${at(pair, 1).y} ${at(pair, 0) === at(pair, 1)} ${at(pair, 0) === at(pair, 0)}`);
const scene                                                                   = { name: "s", points: pair, count: 2 };
scene.points.push(point(5, 6));
print_line(`${scene.points.length} ${at(scene.points, 2).y} ${pair.length}`);
let last         = 0;
for (const p of scene.points) {
  last = p.x;
}
print_line(`${last}`);
