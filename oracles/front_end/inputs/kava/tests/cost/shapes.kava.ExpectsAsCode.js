// The near misses of adversarial pass 13's lies, each a shape the cost
// check reads: a rest at the top of `const [...r] = name`, a callback (an
// item) and a nested function (a row) taken by name, a helper copying its
// parameter by a top-level rest, an object pattern without a rest, and the ports of a
// pattern parameter (destructured in the body) and of default values
// (passed at every call). Adversarial pass 14's: a literal default in a
// loop's head, and the port of any other default (read, then tested in the
// body).
function rest_of(xs: i64[]): i64 cost linear(xs.length) {
  const [...r] = xs;
  return r.length + xs.length;
}

                 
                                 
 

function rows_by_name(xs: i64[]): i64 cost linear(xs.length) {
  let t = 0;
  xs.for_each((r) => {
    t = r;
  });
  return xs.length;
}

                      
                                 
 

function copied(g: i64[]): i64 {
  const [...r] = g;
  return r.length;
}

function copies(xs: i64[]): i64 cost linear(xs.length) {
  return copied(xs) + xs.length;
}

                
                                 
 

function nested_first(grid: i64[][]): i64 cost linear(grid.length) {
  function first(r: i64[]): i64 {
    return r[0];
  }
  let t: i64 = 0;
  for (const row of grid) t += first(row);
  return t;
}

                      
                                      
 

function object_named(xs: i64[]): i64 cost linear(xs.length) {
  const { 0: a } = xs;
  const c: i64[] = [...xs];
  return c.length;
}

                      
                                 
 

function head(xs) {
  const [a] = xs;
  return a;
}

function first_item(xs) cost constant {
  return head(xs);
}

                    
                                 
 

function passed(a: i64[], c: i64): i64 {
  return c + a.length;
}

function passes(xs: i64[]): i64 cost linear(xs.length) {
  let t: i64 = 0;
  for (let i: i64 = 0; i < xs.length; ++i) t += passed(xs, xs.length);
  return t;
}

                
                                 
 

function given(xs, c) cost constant {
  return c + xs.length;
}

               
                                    
 

function literal_default(grid: i64[][]): i64 cost linear(grid.length) {
  let t: i64 = 0;
  for (const [a = 0] of grid) t += a;
  return t;
}

                         
                                  
 

function tested_default(grid: i64[][]): i64 cost linear(grid.length) {
  const fallback: i64 = 0;
  let t: i64 = 0;
  for (const inner of grid) t += inner.length > 0 ? inner[0] : fallback;
  return t;
}

                        
                                  
 

// A literal default on a pattern that binds no name: the near miss of
// refused/cost-pattern-default-unnamed.kava.
function unnamed_default(grid: i64[][]): i64 cost linear(grid.length) {
  let t: i64 = 0;
  for (const [[] = ""] of grid) t += 1;
  return t;
}

                         
                                  
 

// A rest at the top of `const [...] = name` that binds no name: the near
// miss of refused/cost-rest-unnamed-nested.kava.
function unnamed_rest(xs: i64[]): i64 cost linear(xs.length) {
  const [a, ...[]] = xs;
  return xs.length;
}

                      
                                 
 

print_untyped(
  literal_default([[], [2]]),
  unnamed_rest([1, 2, 3]),
  unnamed_default([[], []]),
  tested_default([[], [2]]),
  rest_of([1, 2, 3]),
  rows_by_name([1, 2, 3]),
  copies([1, 2, 3]),
  nested_first([[1, 2], [3]]),
  object_named([1, 2, 3]),
  first_item([4, 5]),
  passes([1, 2]),
  given([1, 2], 3)
);
function print_untyped(...values) {
  print_line(values.join(" "));
}
