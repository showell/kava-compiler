// Type aliases: `type Name = <type>;` at the top level, an alias exactly its
// definition (no new type, so `Point` and `{ x: number, y: number }` are
// one), named anywhere in the file, before its declaration too. Each alias
// is used here in every place a type is written: a parameter, a result, a
// `let` and a `const`, a record's field, an array's items and another
// alias's definition.
function moved(p       , by      )        {
  return { x: p.x + by.dx, y: p.y + by.dy };
}

                                      
                                       
                    
                                          
                 

function walk(start       , steps        )       {
  const out       = [start];
  let here        = start;
  for (const step of steps) {
    here = moved(here, step);
    out.push(here);
  }
  return out;
}

function span(path      )          {
  let first                           = { x: 0, y: 0 };
  let last        = first;
  let seen        = 0;
  for (const p of path) {
    if (seen === 0) first = p;
    last = p;
    ++seen;
  }
  return { from: first, to: last };
}

function counted(path      )        {
  let n        = 0;
  for (const p of path) ++n;
  return n;
}

const steps         = [{ dx: 1, dy: 0 }, { dx: 0, dy: 2 }, { dx: -3, dy: 1 }];
const path       = walk({ x: 0, y: 0 }, steps);
const whole          = span(path);
print_line(`${path.length} ${whole.from.x} ${whole.from.y} ${whole.to.x} ${whole.to.y} ${counted(path)}`);
