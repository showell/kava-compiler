// A closure over state, written as Kava types it: the state in a record and
// named functions given it `inout`, as the city port's seeded source
// and checksum are (benchmark_races/city/README.md, "Porting by refusal"). Untyped
// code may still make and call closures. The near misses, where typed code
// meets a closure, are refused/closure-returned.kava,
// refused/closure-held.kava, refused/closure-passed.kava and
// refused/closure-typed-maker.kava.
                             

function add(      checksum          , text        )       {
  for (const ch of text) checksum.sum = (checksum.sum * 31 + to_i32(ch.char_code_at(0))) % 1000003;
}

function byAge(a     , b     )      {
  return a - b;
}

function counter() {
  let count = 0;
  return () => {
    ++count;
    return count;
  };
}

const checksum           = { sum: 7 };
add(      checksum, "harbor");
const ticks = counter();
ticks();
print_untyped(checksum.sum, ticks(), byAge(40, 30));
function print_untyped(...values) {
  print_line(values.join(" "));
}
