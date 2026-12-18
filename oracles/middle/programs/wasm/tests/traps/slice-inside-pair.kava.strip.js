// trap: kava: a string's `slice` inside a surrogate pair: kava's strings hold whole code points, so a cut can't fall between a pair's two halves
// A cut between the two units of 😀 (a surrogate pair) stops the run, its
// stop's message to stderr and exit 1, after the line before it printed;
// string-slice-beside-pair is the near miss, each cut beside the pair.
const t = "a😀b";
console.log(t.slice(0, 1));
console.log(t.slice(0, 2));
