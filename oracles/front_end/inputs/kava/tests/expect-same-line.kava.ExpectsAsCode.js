// An expect ends at its `;`, so the statement after it on its line is the
// program's own: `x++`'s checked trap stays, in checked and counted modes.
let x      = 2147483647;
       x > 0;++x;
print_line(`${x}`);
