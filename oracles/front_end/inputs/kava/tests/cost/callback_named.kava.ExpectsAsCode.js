// The near misses of refused/cost-join-separator and
// cost-callback-recursion: a join with a literal separator, and a declared
// function handed on as a callback that calls nothing back, over an
// untyped array, since a typed one's callback is written in place.
function bump(x) {
  return x + 1;
}

function main(xs       )                             {
  const joined = xs.join(",");
  const ws = [1, 2];
  ws.map(bump);
  let s      = 0;
  for (const x of xs) {
    s += x;
  }
  return s + joined.length;
}

              
                                                  
 

print_line(`${main([1, 2, 3])}`);
