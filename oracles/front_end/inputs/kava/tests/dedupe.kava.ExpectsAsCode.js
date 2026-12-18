// The sketch's two dedupes: one with a Set, which holds its cost, and the
// classic cliff, `includes` inside a loop over n, which claims the O(n^2) it
// is (the static check refuses a claim of O(n): kava/tests/refused/
// cost-cliff.kava). Both run here, in every mode, and print the same;
// kava/tests/cost/ checks their claims, and the
// `size` generators below, one for each claim, are deleted by strip mode and
// each written as a function nothing calls by checked mode (kava refuses a claim
// with no generator, which nothing would measure).
function dedupe(xs          )                                  {
  const seen              = new Set();
  const out           = [];
  for (const x of xs) {
    if (!seen.has(x)) { seen.add(x); out.push(x); }
  }
  return out;
}

function dedupeSlowly(xs          )                                     {
  const out           = [];
  for (const x of xs) {
    if (!out.includes(x)) out.push(x);
  }
  return out;
}

                
                
                                               
              
 

                      
                
                                               
              
 

const words           = ["kava", "java", "kava", "roc", "java", "node"];
print_line(dedupe(words).join(","));
print_line(dedupeSlowly(words).join(","));
print_line(`${dedupe([]).length} ${dedupeSlowly(["a", "a", "a"]).join(",")}`);
