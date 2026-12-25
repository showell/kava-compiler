// A timer in typed code: timers run only in the playground, so typed Kava
// runs the work in order. The near miss, the same hours as a loop, is timers-as-loop.kava.
function lit(hour: i32): i32 {
  return hour - 18;
}

function main(): void {
  let hour: i32 = 18;
  const clock = setInterval(() => {
    ++hour;
    print_line(`${hour}:00, ${lit(hour)} homes`);
    if (hour === 22) clearInterval(clock);
  }, 0);
}
main();
