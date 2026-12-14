function at(r       , i     )      {
  return r?.[i];
}
console.log(at([4, 5, 6], 2));
console.log(at([4, 5, 6], 9));
