// An owned string's append is O(1) amortized, since it appends in place,
// so a function that builds one in a loop is O(n). The same code on a
// string that isn't owned copies the string at every append: the cost
// runner finds the O(n^2) cliff and names it.
function owned(n     )                     {
      let s = "";
  for (let i      = 0; i < n; i++) s = s + "ab";
  return s.length;
}

               
             
 

function copied(n     )                     {
  let s = "";
  for (let i      = 0; i < n; i++) s = s + "ab";
  return s.length;
}

                
             
 

print_line(`${owned(4)} ${copied(4)}`);
