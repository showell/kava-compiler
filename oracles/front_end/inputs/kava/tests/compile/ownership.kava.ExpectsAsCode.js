// A report built of many owned strings, each grown in place, then handed to
// a writer on one branch and read on the other, the branches joining
// (kava/compile_scaling.shale writes the `//@ repeat` block n times).
//
// **IT STRESSES** the ownership rules (KavaOwnership.roc): each owned value
// is tracked along every path, each `if` splits the paths and its merge
// joins them (`join_all`), and each use looks its variable's state up on
// the path (`tracked_of`). A path holds every owned value in scope, so a
// join that walks each path's whole list of values, and a lookup that scans
// it, cost the number of values in scope: n joins of n values is quadratic
// in a function's owned values. A path kept as a map, or a join that
// touches only what changed, is linear.
//
//@ n 2
//@ bound 2.15
function written(    text        )      {
  return text.length;
}

function report(flag         )      {
  let total      = 0;
//@ repeat
      let part_K = "";
  part_K = part_K + "ab";
  part_K += "c";
  if (flag) {
    total = total + written(    part_K);
  } else {
    total = total + part_K.length;
  }
//@ end
  return total;
}

print_line(`${report(true)} ${report(false)}`);
