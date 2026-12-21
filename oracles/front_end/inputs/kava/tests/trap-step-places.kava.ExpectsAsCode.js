// An integer's step traps wherever its target is: a record's field
// (`c.n++`), a captured variable (a closure's `count++`), each near miss
// printed, then one trap at the end. The wasm ports' counters and fields
// (kava/tests/wasm/) step these places; general policy for the traps.
const c             = { n: 2147483645 };
++c.n;
++c.n;
print_line(`${c.n}`);
let count      = -2147483647;
const down = () => {
  --count;
};
down();
print_line(`${count}`);
--c.n;
print_line(`${c.n}`);
down();
