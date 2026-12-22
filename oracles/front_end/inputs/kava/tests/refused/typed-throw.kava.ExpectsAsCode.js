// General policy: typed code has no exceptions (the campfire port, canvas/campfire/campfire.kava, uses none).
function first(xs       )      {
  for (const x of xs) return x;
  throw new Error("empty");
}
print_line(`${first([1])}`);
