let STASH          = [];
function main(xs       , from     )                                                                            {
  STASH.push(xs);
  let t      = 0;
  for (let i = from; i < xs.length; ++i) ++t;
  return t;
}

              
                       
 
