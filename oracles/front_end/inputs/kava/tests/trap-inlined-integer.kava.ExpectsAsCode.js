// An inlined callee's integer parameter (x86/roc/Lowering.roc,
// `inlined_integers`) keeps its trap: `run - 1` past -(2^53 - 1) stops the
// program with checked mode's message, after the lines before it.
function down(run     )      {
  return run - 1;
}

function stepped(start     , n     )      {
  let run      = start;
  for (let i      = 0; i < n; ++i) {
    run = down(run);
    print_line(`${run}`);
  }
  return run;
}

print_line(`${stepped(-9007199254740989, 4)}`);
