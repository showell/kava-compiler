// A sort with no comparator: kava wants one, written at the call. The near
// miss is arity-replacements.kava's `sort((a, b) => a - b)`.
const xs        = [3, 1, 2];
xs.sort();
print_line(`${xs.join(",")}`);
