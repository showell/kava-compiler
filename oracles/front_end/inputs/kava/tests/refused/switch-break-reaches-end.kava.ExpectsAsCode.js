// A `break` leaves the `switch`, so the function can reach its end. The
// near miss is switch-returns.kava.
function sectorOf(job: string): string {
  switch (job) {
    case "nurse":
      break;
    default:
      return "other";
  }
}

print_line(`${sectorOf("nurse")}`);
