// The second file of expect-program.program: its lines are counted from
// its own first line, not the whole program's.
const room      = area(3, 4);
expect room === 12;
expect area(room, 2) === 25;
print_line(`${room}`);
