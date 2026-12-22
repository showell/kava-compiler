// General policy: typed code has no exceptions (the campfire port, canvas/campfire/campfire.kava, uses none).
function first(xs: i32[]): i32 {
  for (const x of xs) return x;
  throw new Error("empty");
}
print_line(`${first([1])}`);
