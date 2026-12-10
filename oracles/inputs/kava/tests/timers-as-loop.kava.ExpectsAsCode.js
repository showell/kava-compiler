// The evening's hours run in order, as a loop: the near miss of
// refused/timers.kava (the city race's finale, benchmark_kava_programs/city.kava).
function lit(hour     )      {
  return hour - 18;
}

for (let hour      = 19; hour <= 22; hour++) console.log(`${hour}:00, ${lit(hour)} homes`);
