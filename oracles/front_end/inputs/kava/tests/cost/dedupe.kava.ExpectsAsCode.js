// The sketch's good dedupe: a Set's `has` and `add` are O(1), so the loop
// over n is O(n), as claimed. The cost runner must pass it.
function dedupe(xs          )                                  {
  const seen              = new Set();
  const out           = [];
  for (const x of xs) {
    if (!seen.has(x)) { seen.add(x); out.push(x); }
  }
  return out;
}

// n words, every second one a repeat of the one before it.
                
                
                                                               
              
 

print_line(dedupe(["kava", "java", "kava", "roc"]).join(","));
