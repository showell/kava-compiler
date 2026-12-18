// A conditional gives each side the type of the place it goes to, so a
// fresh `[]` or record on either side fits it, as it would standing alone.
// queens.kava's `focus >= 0 ? e.before.slice(0, focus) : []` motivated it.
                            

function below(cols       , focus     )        {
  return focus >= 0 ? cols.slice(0, focus) : [];
}

function origin(p   , keep         )    {
  return keep ? p : { x: 0, y: 0 };
}

print_line(`${below([3, 1, 4], 2).join(",")} ${below([3, 1, 4], -1).length} ${origin({ x: 2, y: 5 }, false).y}`);
