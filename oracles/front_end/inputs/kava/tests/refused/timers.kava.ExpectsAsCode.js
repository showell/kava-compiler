// refused: type: `clearInterval`: timers run only in the playground, not in typed Kava: run the work in order (a loop) instead (line 13, column 35)
// A timer in typed code: timers run only in the playground, so typed Kava
// runs the work in order. The near miss, the same hours as a loop, is timers-as-loop.kava.
function lit(hour     )      {
  return hour - 18;
}

function main()       {
  let hour      = 18;
  const clock = setInterval(() => {
    ++hour;
    print_line(`${hour}:00, ${lit(hour)} homes`);
    if (hour === 22) clearInterval(clock);
  }, 0);
}
main();
