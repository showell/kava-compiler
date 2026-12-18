// refused: builtins: `globalThis` reaches every builtin by another name, past the rules that hold each one: call a builtin by its own name (line 6, column 1)
// A timer reached through the global object: typed code may not read
// `globalThis`, which names every builtin again past the rules that hold
// each one. The near miss is timers-as-loop.kava.
const xs        = [1];
globalThis.setTimeout(() => { xs.push(2); }, 0);
print_line(`${xs.length}`);
