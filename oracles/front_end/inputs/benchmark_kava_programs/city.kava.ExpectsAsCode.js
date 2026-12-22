// arguments: 2 10
// city.kava: the city race's kava contestant (benchmark_races/city/README.md),
// roc-js-interpreter's benchmark_kava_programs/city.kava (2026-12-08) with
// the fair rewrite for the wasm race (that README's audit), raced against
// benchmark_roc_programs/CityRace.roc. The race: a day in a little simulated
// city (the playground's all_features_city_day.kava), made into fixed work.
// The day is the original's six stages in a function, run ROUNDS times,
// each round with a seed of its own, so no two rounds build the same city.
// The first round talks: it prints what the original prints, stage by
// stage. The rest are silent, so printing stays out of the timed work. Each
// stage's checksum is folded into a ledger of its own across the rounds;
// after the last round the evening is counted, and the run ends by printing
// every ledger and the ledgers combined.
// SIZE scales one city: the residents, the street map, the sieve and the
// newsletter all grow with it. ROUNDS is the number of days. Both are the
// full size's; a run gives its own as arguments, ROUNDS then SIZE, as
// benchmark_races/run_wasm_race.shale gives them to both contestants, so no
// compiler knows them before the run. With none, the run is the full size.
const SIZE      = 10;
const ROUNDS      = 15000;
const rounds      = process.argv.length > 2 ? to_i32(Number(process.argv[2])) : ROUNDS;
const size      = process.argv.length > 3 ? to_i32(Number(process.argv[3])) : SIZE;

// ── Two tools every stage uses: a seeded random source and a checksum ──

// The same seed gives the same city on every run, in every engine. A
// source is a record, `{ state }`, its state the number it last made, and
// `draw` the next number below `n`.
                             

function draw(      random        , n     )      {
  random.state = (random.state * 75 + 74) % 65537;
  return random.state % n;
}

// A running hash of every text a stage adds to it: a record, `{ sum }`,
// seeded with 7, and `add` its texts' characters, in order.
                             

function add(      checksum          , values          )       {
  for (const value of values) {
    for (const ch of value) checksum.sum = (checksum.sum * 31 + to_i32(ch.char_code_at(0))) % 1000003;
  }
}

const FIRST           = ["ada", "bo", "cy", "dee", "eli", "fay", "gus", "hal", "ivy", "jo"];
const LAST           = ["stone", "brook", "hill", "marsh", "wood"];
const DISTRICTS           = ["harbor", "market", "old town", "uplands"];
const JOBS           = ["baker", "nurse", "doctor", "teacher", "smith", "clerk", "none"];
const NEWS           = [
  "The market opens early, and the bakers sell bread by the harbor.",
  "A doctor and a nurse walk the uplands; the old town sleeps.",
  "Teachers say the smith fixed the bell, and the bell rings again!",
];
const STAGES           = ["census", "clerk", "sort", "streets", "sieve", "words", "evening"];
// The marks the newsletter's words lose before they are counted.
const MARKS           = [",", ".", ";", "!"];

// The subset has no parseInt, so digits are read one at a time.
function parseNumber(text        )      {
  let n      = 0;
  for (const digit of text) n = n * 10 + (to_i32(digit.char_code_at(0)) - 48);
  return n;
}

function byDistrictThenAge(     a          ,      b          )      {
  if (a.district !== b.district) return a.district < b.district ? -1 : 1;
  if (a.age !== b.age) return b.age - a.age;
  return a.id - b.id;
}

// A resident's place in the order as one number: its district's place in
// DISTRICTS (written in the order of the names), then the eldest first, then
// the id. Ids are unique, so no two residents share a key.
function orderKey(     r          )      {
  let place      = 0;
  while (DISTRICTS[place] !== r.district) ++place;
  return place * 1099511627776 + to_i64(1000 - r.age) * 16777216 + r.id;
}

// The residents' places in `residents`, in order: the records stay where
// they are, lent, and the sort moves their places (the audit's "residents
// changed on both sides").
function mergeSort(     residents            , items       )        {
  if (items.length <= 1) return items;
  const middle = div_trunc(items.length, 2);
  const left = mergeSort(     residents, items.slice(0, middle));
  const right = mergeSort(     residents, items.slice(middle, items.length));
  const merged        = [];
  let i      = 0;
  let j      = 0;
  while (i < left.length && j < right.length) {
    if (byDistrictThenAge(     residents[left[i]],      residents[right[j]]) <= 0) { merged.push(left[i]); ++i; }
    else { merged.push(right[j]); ++j; }
  }
  return [...merged, ...left.slice(i, left.length), ...right.slice(j, right.length)];
}

// node's layout of a value's parts inside `open` and `close`, as
// node's util.inspect writes them `depth` columns in: on one line when they fit its
// 80 columns, else a part a line, indented two more. (node also groups an
// array of more than six items, and keeps only three levels on one line;
// nothing the race prints is either.) The census prints its object by it.
function laidOut(parts          , open        , close        , depth     )         {
  const count = parts.length;
  const start = count + depth + open.length + 10;
  let total = count + start;
  for (const part of parts) total += part.length;
  const joined = parts.join(", ");
  if (count + start + count <= 80 && total <= 80 && !joined.includes("\n")) return `${open} ${joined} ${close}`;
  const indentation = `\n${" ".repeat(depth)}`;
  return `${open}${indentation}  ${parts.join(`,${indentation}  `)}${indentation}${close}`;
}

// Each home turns its lights on at an hour of its own, from 18:00 to 23:00.
function litIn(     residents            , hour     )      {
  let lit      = 0;
  for (const r of residents) if (18 + (r.house % 6) <= hour) ++lit;
  return lit;
}

function sectorOf(job        )         {
  switch (job) {
    case "nurse":
    case "doctor":
      return "health";
    case "baker":
    case "smith":
      return "trade";
    default:
      return "other";
    case "teacher":
      return "schools";
  }
}

// Health workers get both perks, teachers the second.
function perksOf(sector        )      {
  let perks      = 0;
  switch (sector) {
    case "health":
      perks += 2;
    case "schools":
      perks += 1;
      break;
    default:
      perks = 0;
  }
  return perks;
}

// Why no one can be `age`, or "" when someone can.
function ageRefusal(age     )         {
  if (age < 0 || age > 130) return `no one is ${age}`;
  return "";
}

// A street corner's name.
function corner(x     , y     )         {
  return `${x},${y}`;
}

// The streets with a street both ways between corners `a` and `b`, unless
// either is closed. The streets and the closed corners are arguments, as
// CityRace.roc's `linked_streets` takes them.
function connect(      streets                       ,      closed             , a        , b        , length     )       {
  if (closed.has(a) || closed.has(b)) return;
  const ways        = [{ from: a, to: b }, { from: b, to: a }];
  for (const way of ways) {
    if (!streets.has(way.from)) streets.set(way.from, []);
    streets.get(way.from).push({ to: way.to, length });
  }
}

// Dijkstra's algorithm from `start`, picking the nearest open corner by a
// scan, the streets an argument, as CityRace.roc's `shortest_walks`.
function shortestWalks(     streets                       , start        )            {
      const distance                   = new Map();
  distance.set(start, 0);
      const previous                      = new Map();
      const done              = new Set();
  while (true) {
    let nearest = "";
    for (const [place, d] of distance) {
      if (!done.has(place) && (nearest === "" || d < distance.get(nearest))) nearest = place;
    }
    if (nearest === "") break;
    done.add(nearest);
    if (!streets.has(nearest)) continue;
    for (const street of streets.get(nearest)) {
      const through = distance.get(nearest) + street.length;
      if (!distance.has(street.to) || through < distance.get(street.to)) {
        distance.set(street.to, through);
        previous.set(street.to, nearest);
      }
    }
  }
  return { distance, previous };
}

// One day in the city: the six stages and the evening's count. It gives the
// checksum after each stage, in STAGES' order, and the residents, for the
// timers after the last day. When `talk` is true it prints what
// 54-big-daddy.js prints.
// A district's people in the census and their ages summed.
                                                    

// Dijkstra's answer: each corner's distance from the start, and the corner
// before it on the shortest walk.
                                                                           

// A way out of a corner: the corner it reaches and the street's length.
                                          

// A street both ways: from one corner to the other.
                                        

// A word of the newsletter and how often it was used.
                                          

                                                                                               

// A day's checksums, a stage's each, and its residents.
                                                  

function day(seed     , talk         )          {
  const random         = { state: seed };
  const checksum           = { sum: 7 };
      const sums        = [];

  // ── Stage 1: the census, written as text and read back ──

  let censusText = "";
  for (let i      = 0; i < size * 20; ++i) {
    const name = `${FIRST[draw(      random, FIRST.length)]} ${LAST[draw(      random, LAST.length)]}`;
    const district = DISTRICTS[draw(      random, DISTRICTS.length)];
    const job = JOBS[draw(      random, JOBS.length)];
    // A resident with no job leaves the last field out.
    const fields           = [name, district, String(18 + draw(      random, 70)), String(1 + draw(      random, size * 300))];
    if (job !== "none") fields.push(job);
    censusText += `  ${fields.join(" ; ")}\n`;
  }

      const residents             = [];
  for (const line of censusText.split("\n")) {
    if (line.trim() === "") continue;
    const fields           = [];
    for (const field of line.split(";")) fields.push(field.trim());
    // A resident with no job has four fields, and is retired.
    const job = fields.length > 4 ? fields[4] : "retired";
    residents.push({ id: residents.length, name: fields[0], district: fields[1], age: parseNumber(fields[2]), house: parseNumber(fields[3]), job });
  }

  const sectors                   = new Map();
  for (const resident of residents) {
    const sector = sectorOf(resident.job);
    sectors.set(sector, (sectors.has(sector) ? sectors.get(sector) : 0) + 1);
  }

  const byDistrict                             = new Map();
  // The census's running facts, in locals, as CityRace.roc keeps them: the
  // oldest, by its place in `residents`, is the first to begin with.
  let oldest      = 0;
  let place      = 0;
  let anyDoctor          = false;
  let allAdults          = true;
  let perks      = 0;
  for (const person of residents) {
    const district = person.district;
    const age = person.age;
    const entry                = byDistrict.has(district) ? byDistrict.get(district) : { people: 0, totalAge: 0 };
    ++entry.people;
    entry.totalAge += age;
    byDistrict.set(district, entry);

    if (age > residents[oldest].age) oldest = place;
    ++place;
    anyDoctor = anyDoctor || person.job === "doctor";
    allAdults = allAdults && age >= 18;
    perks += perksOf(sectorOf(person.job));
  }

  for (const [district, count] of byDistrict) add(      checksum, [district, String(count.people), String(count.totalAge)]);
  for (const [sector, count] of sectors.entries()) add(      checksum, [sector, String(count)]);
  sums.push(checksum.sum);
  if (talk) {
    print_line(`census: ${residents.length} residents in ${byDistrict.size} districts, checksum ${checksum.sum}`);
    const oldestParts           = [`id: ${residents[oldest].id}`, `name: '${residents[oldest].name}'`, `district: '${residents[oldest].district}'`, `age: ${residents[oldest].age}`, `house: ${residents[oldest].house}`, `job: '${residents[oldest].job}'`, `sector: '${sectorOf(residents[oldest].job)}'`];
    const sectorParts           = [];
    for (const [sector, count] of sectors) sectorParts.push(`'${sector}' => ${count}`);
    const flagParts           = [`${anyDoctor}`, `${allAdults}`, `${perks}`];
    const shown           = [`oldest: ${laidOut(oldestParts, "{", "}", 2)}`, `sectors: ${laidOut(sectorParts, `Map(${sectors.size}) {`, "}", 2)}`, `flags: ${laidOut(flagParts, "[", "]", 2)}`];
    print_line(laidOut(shown, "{", "}", 0));
  }

  // ── Stage 2: the clerk's office, where lookups can miss ──

  // Each resident's place in `residents`, by id.
  const registry                = new Map();
  for (let k      = 0; k < residents.length; ++k) registry.set(residents[k].id, k);

  let lookups      = 0;
  let missing      = 0;
  const ids        = [3, -1, residents.length, 7];
  for (const id of ids) {
    ++lookups;
    if (registry.has(id)) add(      checksum, [residents[registry.get(id)].name]);
    else ++missing;
  }
  const refused = ageRefusal(residents[oldest].age + 100);
  add(      checksum, [String(lookups), String(missing), refused]);
  sums.push(checksum.sum);
  if (talk) print_line(`clerk: ${lookups} lookups, ${missing} missing, ${refused}, checksum ${checksum.sum}`);

  // ── Stage 3: the residents in order, by merge sort, checked by sort ──

  const places        = [];
  for (let k      = 0; k < residents.length; ++k) places.push(k);
  const ordered = mergeSort(     residents, places);
  // The check sorts each resident's order key (orderKey), so its callback
  // reaches into no record.
  const keys        = [];
  for (const r of residents) keys.push(orderKey(     r));
  const expected        = [...keys];
  expected.sort((a, b) => (a < b ? -1 : a > b ? 1 : 0));
  // The keys are unique, so the same keys in the same places are the same order.
  let agrees          = true;
  for (let k      = 0; k < ordered.length; ++k) if (keys[ordered[k]] !== expected[k]) agrees = false;
  for (let k      = 0; k < ordered.length; k += 25) add(      checksum, [String(residents[ordered[k]].id)]);
  const eldest           = [];
  for (const d of DISTRICTS) {
    let name = "nobody";
    for (const k of ordered) {
      if (residents[k].district === d) {
        name = residents[k].name;
        break;
      }
    }
    eldest.push(name);
  }
  add(      checksum, [`${agrees}`]);
  sums.push(checksum.sum);
  if (talk) {
    print_line(`sort: ${ordered.length} sorted, agrees with sort: ${agrees}, checksum ${checksum.sum}`);
    const eldestParts           = [];
    for (const name of eldest) eldestParts.push(`'${name}'`);
    print_line(`eldest by district: ${laidOut(eldestParts, "[", "]", 0)}`);
  }

  // ── Stage 4: the shortest walk from city hall to each district ──

  const WIDTH      = 4 + to_i32(math_floor(size / 2));
      const streets                        = new Map();
      const closed              = new Set();
  for (let y      = 0; y < WIDTH; ++y) {
    for (let x      = 0; x < WIDTH; ++x) {
      if ((x + y) % 2 === 1 && draw(      random, 9) === 0) closed.add(corner(x, y));
    }
  }
  closed.delete(corner(0, 0));

  for (let y      = 0; y < WIDTH; ++y) {
    for (let x      = 0; x < WIDTH; ++x) {
      const here = corner(x, y);
      if (x + 1 < WIDTH) connect(      streets,      closed, here, corner(x + 1, y), 1 + draw(      random, 5));
      if (y + 1 < WIDTH) connect(      streets,      closed, here, corner(x, y + 1), 1 + draw(      random, 5));
    }
  }

      const walks        = shortestWalks(     streets, corner(0, 0));

  // The first closed corner, in reading order.
  let firstClosed = "none";
  search: for (let y      = 0; y < WIDTH; ++y) {
    for (let x      = 0; x < WIDTH; ++x) {
      if (closed.has(corner(x, y))) {
        firstClosed = corner(x, y);
        break search;
      }
    }
  }

  const far = corner(WIDTH - 1, WIDTH - 1);
  const walk           = [];
  let at = walks.distance.has(far) ? far : "";
  while (at !== "") {
    walk.unshift(at);
    at = walks.previous.has(at) ? walks.previous.get(at) : "";
  }

  let totalDistance      = 0;
  for (const d of walks.distance.values()) totalDistance += d;
  const straight = math_sqrt((WIDTH - 1) * (WIDTH - 1) * 2);
  add(      checksum, [String(walks.distance.size), String(totalDistance), String(walk.length), firstClosed]);
  sums.push(checksum.sum);
  if (talk) {
    print_line(`streets: ${WIDTH}x${WIDTH} corners, ${closed.size} closed (first ${firstClosed}), ${walks.distance.size} reachable`);
    print_line(`  the far corner is ${walks.distance.has(far) ? String(walks.distance.get(far)) : "unreachable"} blocks away, ${math_round(straight * 100)} hundredths as the crow flies, ${walk.length} corners on the way`);
    print_line(`  checksum ${checksum.sum}`);
  }

  // ── Stage 5: which house numbers are prime, by the sieve of Eratosthenes ──

  const LIMIT = size * 300;
  const isPrime            = [];
  for (let n      = 0; n <= LIMIT; ++n) isPrime.push(n >= 2);
  for (let p      = 2; p * p <= LIMIT; ++p) {
    if (!isPrime[p]) continue;
    for (let multiple      = p * p; multiple <= LIMIT; multiple += p) isPrime[multiple] = false;
  }
  let primeCount      = 0;
  for (let n      = 0; n <= LIMIT; ++n) if (isPrime[n]) ++primeCount;
  // The residents who live at a prime, counted.
  let lucky      = 0;
  for (const resident of residents) if (isPrime[resident.house]) ++lucky;
  const largest = isPrime.last_index_of(true);
  add(      checksum, [String(primeCount), String(lucky), String(largest)]);
  sums.push(checksum.sum);
  if (talk) print_line(`sieve: ${primeCount} primes up to ${LIMIT}, the largest ${largest}; ${lucky} residents live at a prime, checksum ${checksum.sum}`);

  // ── Stage 6: the newsletter, and its words counted ──

  let newsletter         = "";
  for (let issue      = 1; issue <= size * 4; ++issue) {
    const pick = draw(      random, residents.length);
    newsletter += `${NEWS[issue % NEWS.length]} ${residents[pick].name.to_upper_case()} of ${residents[pick].district} writes in. `;
  }

  const counts                   = new Map();
  for (const raw of newsletter.split(" ")) {
    let word = raw.to_lower_case();
    for (const mark of MARKS) word = word.replace_all(mark, "");
    if (word === "") continue;
    counts.set(word, (counts.has(word) ? counts.get(word) : 0) + 1);
  }
  // Each word and how often it was used, the most used first, then by the word.
  const ranked          = [];
  for (const [word, count] of counts) ranked.push({ word, count });
  ranked.sort((a, b) => (a.count !== b.count ? b.count - a.count : a.word < b.word ? -1 : 1));
  let longest = "";
  for (const word of counts.keys()) if (word.length > longest.length) longest = word;
  for (let k      = 0; k < math_min(10, ranked.length); ++k) add(      checksum, [ranked[k].word, String(ranked[k].count)]);
  add(      checksum, [longest]);
  sums.push(checksum.sum);
  if (talk) {
    print_line(`words: ${counts.size} distinct, the longest "${longest}", checksum ${checksum.sum}`);
    const most           = [];
    for (let k      = 0; k < math_min(4, ranked.length); ++k) most.push(laidOut([`'${ranked[k].word}'`, `${ranked[k].count}`], "[", "]", 2));
    print_line(`most used: ${laidOut(most, "[", "]", 0)}`);
    print_line(`${"headline:".pad_end(12, " ")}${newsletter.slice(0, newsletter.index_of(".") + 1)}`);
  }

  // ── The evening's count: the lights on at each hour, 19:00 to 22:00 ──

  for (let hour      = 19; hour <= 22; ++hour) add(      checksum, [String(hour), String(litIn(     residents, hour))]);
  sums.push(checksum.sum);

  return { sums, residents };
}

// ── The days, each stage's checksum kept in a ledger of its own ──

const ledgers             = [];
for (const stage of STAGES) ledgers.push({ sum: 7 });
// The last day kept whole, its residents read at evening (Steve 12-17: a
// field's loan waits, so the Day is held, not its residents alone).
    let lastCity      = { sums: [], residents: [] };
for (let round      = 0; round < rounds; ++round) {
      const today      = day(2026 + round, round === 0);
  for (let k      = 0; k < today.sums.length; ++k) {
    const ledger           = { sum: ledgers[k].sum };
    add(      ledger, [String(today.sums[k])]);
    ledgers[k] = ledger;
  }
  lastCity =     today;
}

// ── The finale: evening falls on the last day's city, in order ──
// (Timers run only in the playground, not in typed Kava, so the evening is
// a loop: the lines come in the order node's timers printed them.)

print_line(`${rounds} days in the city; the last waits for evening`);
for (let hour      = 19; hour <= 22; ++hour) print_line(`${hour}:00, lights on in ${litIn(     lastCity.residents, hour)} homes`);
const combined           = { sum: 7 };
for (const ledger of ledgers) add(      combined, [String(ledger.sum)]);
const stageSums           = [];
for (let k      = 0; k < STAGES.length; ++k) stageSums.push(`${STAGES[k]} ${ledgers[k].sum}`);
print_line(`ledgers: ${stageSums.join(", ")}`);
const report           = [`rounds: ${rounds}`, `size: ${size}`, "done: true", `combined: ${combined.sum}`];
print_line(`midnight: ${laidOut(report, "{", "}", 0)}`);
