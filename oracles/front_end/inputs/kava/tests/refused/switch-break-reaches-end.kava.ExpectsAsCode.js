// refused: type: `sectorOf` can reach its end, which gives `undefined`, and its result is string: end each way with a `return` (line 4, column 1)
// A `break` leaves the `switch`, so the function can reach its end. The
// near miss is switch-returns.kava.
function sectorOf(job        )         {
  switch (job) {
    case "nurse":
      break;
    default:
      return "other";
  }
}

print_line(`${sectorOf("nurse")}`);
