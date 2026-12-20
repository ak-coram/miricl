// Build and launcher tooling. The output is one ordinary gzip member.
// Each chunk bounds the match index and parse workspace, while retaining
// the full DEFLATE window across chunk and block boundaries. Price literals
// and matches, find promising block boundaries, then compare actual bit
// counts including the trees and stored-block padding before writing.
import {crc32, gzipSync, gunzipSync} from 'node:zlib';

const lengthBase = [3,4,5,6,7,8,9,10,11,13,15,17,19,23,27,31,35,
  43,51,59,67,83,99,115,131,163,195,227,258];
const distanceBase = [1,2,3,4,5,7,9,13,17,25,33,49,65,97,129,193,
  257,385,513,769,1025,1537,2049,3073,4097,6145,8193,12289,16385,24577];
const permutation = [16,17,18,0,8,7,9,6,10,5,11,4,12,3,13,2,14,1,15];
const lengths = new Uint16Array(259);
const distances = new Uint8Array(32769);
const extra = new Uint8Array(316);
for (let i = 0; i < lengthBase.length; i++) {
  lengths.fill(i + 257, lengthBase[i], lengthBase[i + 1]);
  extra[257 + i] = i === 28 ? 0 : Math.max(0, (i >> 2) - 1);
}
for (let i = 0; i < distanceBase.length; i++) {
  distances.fill(i, distanceBase[i], distanceBase[i + 1]);
  extra[286 + i] = Math.max(0, (i >> 1) - 1);
}
const fixedL = new Uint8Array(288).fill(8).fill(9, 144, 256).fill(7, 256, 280);
const fixedD = new Uint8Array(32).fill(5);
const fixed = Uint8Array.from([...fixedL.subarray(0, 286), ...fixedD.subarray(0, 30)]);

// Each record packs a distance symbol, match length and distance minus one.
// Retain the longest visited match per distance code. A farther distance
// code may be common enough in this block to be cheaper than a nearby one.
// The chains progressively skip short matches once we find a longer one.
function matches(bytes, offset, end) {
  const size = end - offset;
  const head = new Uint32Array(3 << 17);
  const link = new Uint32Array(3 << 15);
  const lastEnd = new Uint32Array(32769);
  const starts = new Uint32Array(size + 1);
  let list = new Uint32Array(3 * size + 16), count = 0;
  for (let i = Math.max(0, offset - 32768); i < end; i++) {
    if (i >= offset) starts[i - offset] = count;
    if (i + 2 >= end) continue;
    const b3 = bytes[i] | bytes[i + 1] << 8 | bytes[i + 2] << 16;
    const b4 = b3 | bytes[i + 3] << 24;
    const b8 = bytes[i + 4] | bytes[i + 5] << 8 | bytes[i + 6] << 16 | bytes[i + 7] << 24;
    const h3 = Math.imul(b3, 0x9e3779b1) >>> 15;
    const h4 = (1 << 17) + (Math.imul(b4, 0x9e3779b1) >>> 15);
    const h8 = (2 << 17) + (Math.imul(b4 ^ Math.imul(b8, 0x85ebca77), 0x9e3779b1) >>> 15);
    const slot = i & 32767;
    if (i >= offset) {
      if (count + 30 > list.length) {
        const bigger = new Uint32Array(Math.ceil(list.length * 1.5) + 30);
        bigger.set(list);
        list = bigger;
      }
      let chain = 0, lastCode = -1;
      const maximum = Math.min(end - i, 258), start = count;
      let remaining = 4096;
      for (let j = head[h3] - 1; j >= 0 && i - j <= 32768 && remaining-- > 0;
           j = link[chain + (j & 32767)] - 1) {
        const d = i - j, dc = distances[d];
        const check = dc === lastCode ? (list[count - 1] >>> 15) & 511 :
          chain === 65536 ? 7 : chain ? 3 : 2;
        if (bytes[j + check] !== bytes[i + check] || bytes[i] !== bytes[j] ||
            bytes[i + 1] !== bytes[j + 1] || bytes[i + 2] !== bytes[j + 2]) continue;
        let length = Math.max(3, lastEnd[d] - i);
        while (length < maximum && bytes[j + length] === bytes[i + length]) length++;
        lastEnd[d] = i + length;
        if (length <= check) continue;
        if (dc === lastCode) count--;
        list[count++] = dc << 24 | length << 15 | d - 1;
        lastCode = dc;
        if (length === maximum) break;
        chain = length >= 8 ? 65536 : length >= 4 ? 32768 : 0;
      }
      // parse walks lengths in descending order, updating the cheapest
      // eligible distance as it goes. Keep equal-length records together.
      for (let k = start + 1; k < count; k++) {
        const item = list[k];
        let p = k;
        while (p > start && (list[p - 1] & 0xff8000) > (item & 0xff8000)) {
          list[p] = list[p - 1];
          p--;
        }
        list[p] = item;
      }
    }
    link[slot] = head[h3];
    link[32768 + slot] = head[h4];
    link[65536 + slot] = head[h8];
    head[h3] = head[h4] = head[h8] = i + 1;
  }
  starts[size] = count;
  return {bytes, offset, starts, list, cost: new Float64Array(size + 1), step: new Uint32Array(size)};
}

function symbol(token) {
  return token < 256 ? token : lengths[(token >>> 15) & 511];
}

function tally(tokens) {
  const freq = new Uint32Array(316);
  freq[256] = 1;
  for (const token of tokens) {
    freq[symbol(token)]++;
    if (token >= 256) freq[286 + (token >>> 24)]++;
  }
  return freq;
}

function prices(freq, tree, weight = 0, skew = false) {
  const result = new Float64Array(316);
  for (const [a, b] of [[0, 286], [286, 316]]) {
    let total = 0, peak = 0;
    for (let i = a; i < b; i++) {
      total += freq[i];
      peak = Math.max(peak, freq[i]);
    }
    // A strict majority takes a one-bit leaf. Price the other symbols
    // within the remaining subtree, including the bit that reaches it.
    if (skew && peak * 2 > total && peak < total) total = 2 * (total - peak);
    for (let i = a; i < b; i++) {
      const ideal = Math.max(1, Math.log2(Math.max(1, total) / (freq[i] || 0.5)));
      result[i] = tree?.[i] ? (1 - weight) * ideal + weight * tree[i] : ideal;
    }
  }
  return result;
}

// Solve the shortest path backwards. Descending record lengths provide
// the cheapest known distance for each interval of feasible lengths.
function solve({bytes, offset, starts, list, cost, step}, start, end, price, split = false) {
  const lenCost = new Float64Array(259), distCost = new Float64Array(30);
  for (let l = 3; l <= 258; l++) lenCost[l] = price[lengths[l]] + extra[lengths[l]];
  for (let d = 0; d < 30; d++) distCost[d] = price[286 + d] + extra[286 + d];
  cost[end] = split ? Infinity : 0;
  for (let i = end - 1; i >= start; i--) {
    let chosen = bytes[offset + i], best = price[chosen] + cost[i + 1];
    let cheapest = Infinity, reference = 0;
    const first = starts[i];
    for (let j = starts[i + 1] - 1; j >= first; j--) {
      const match = list[j], dc = match >>> 24;
      if (distCost[dc] <= cheapest) {
        cheapest = distCost[dc];
        reference = match & ~0xff8000;
      }
      const prior = j > first ? (list[j - 1] >>> 15) & 511 : 2;
      for (let l = Math.min((match >>> 15) & 511, end - i); l > prior; l--) {
        const candidate = cheapest + lenCost[l] + cost[i + l];
        if (candidate < best) {
          best = candidate;
          chosen = reference | l << 15;
        }
      }
    }
    // The old entry is the right block's cost starting here. Neither
    // side can be empty, and 256 is never a literal or packed match.
    if (split && i > start && cost[i] <= best) {
      best = cost[i];
      chosen = 256;
    }
    cost[i] = best;
    step[i] = chosen;
  }
}

function path(step, start, end) {
  let used = 0;
  for (let i = start; i < end;) {
    const token = step[i];
    step[start + used++] = token;
    i += token < 256 ? 1 : (token >>> 15) & 511;
  }
  return step.slice(start, start + used);
}

function parse(matcher, start, end, price) {
  solve(matcher, start, end, price);
  return path(matcher.step, start, end);
}

function offsets(tokens) {
  const result = new Uint32Array(tokens.length + 1);
  for (let i = 0; i < tokens.length; i++)
    result[i + 1] = result[i] + (tokens[i] < 256 ? 1 : (tokens[i] >>> 15) & 511);
  return result;
}

function seed(matcher, size) {
  const first = parse(matcher, 0, size, fixed), pos = offsets(first);
  const result = new Uint32Array(size);
  let written = 0;
  for (let a = 0; a < first.length; a += 6144) {
    const b = Math.min(a + 6144, first.length);
    const model = prices(tally(first.subarray(a, b)));
    const local = parse(matcher, pos[a], pos[b], model);
    result.set(local, written);
    written += local.length;
  }
  return result.subarray(0, written);
}

// Exact length-limited Huffman construction. Fall back to package-merge
// only for trees whose unrestricted codes exceed the DEFLATE limit.
function huffman(freq, limit) {
  const result = new Uint8Array(freq.length), symbols = [];
  for (let i = 0; i < freq.length; i++) if (freq[i]) symbols.push(i);
  const n = symbols.length;
  if (n <= 1) {
    result[symbols[0] ?? 0] = 1;
    return result;
  }
  symbols.sort((a, b) => freq[a] - freq[b]);
  const weights = new Uint32Array(2 * n), parent = new Uint16Array(2 * n);
  for (let i = 0; i < n; i++) weights[i] = freq[symbols[i]];
  let leaf = 0, branch = n;
  for (let i = n; i < 2 * n - 1; i++) {
    for (let k = 0; k < 2; k++) {
      const child = leaf < n && (branch === i || weights[leaf] <= weights[branch]) ? leaf++ : branch++;
      weights[i] += weights[child];
      parent[child] = i;
    }
  }
  for (let i = 2 * n - 3; i >= 0; i--) {
    parent[i] = 1 + parent[parent[i]];
    if (i < n) result[symbols[i]] = parent[i];
  }
  if (parent[0] <= limit) return result;

  const leaves = symbols.map(s => ({s, weight: freq[s]}));
  let list = leaves;
  for (let level = 1; level < limit; level++) {
    const merged = [];
    let j = 0;
    for (let i = 1; i < list.length; i += 2) {
      const left = list[i - 1], right = list[i], weight = left.weight + right.weight;
      while (j < n && leaves[j].weight <= weight) merged.push(leaves[j++]);
      merged.push({left, right, weight});
    }
    while (j < n) merged.push(leaves[j++]);
    list = merged;
  }
  result.fill(0);
  function unpack(item) {
    if (item.left) {
      unpack(item.left);
      unpack(item.right);
    } else result[item.s]++;
  }
  for (let i = 0; i < 2 * n - 2; i++) unpack(list[i]);
  return result;
}

function makeTree(freq) {
  const widths = new Uint8Array(316);
  widths.set(huffman(freq.subarray(0, 286), 15));
  widths.set(huffman(freq.subarray(286), 15), 286);
  return widths;
}

function runExtra(s) {
  return s < 16 ? 0 : s === 16 ? 2 : s === 17 ? 3 : 7;
}

// A second shortest path chooses code-length repeats, including repeats
// that cross the boundary between the two alphabets.
function header(widths, prices = new Uint8Array(19).fill(4)) {
  let nl = 286, nd = 30;
  while (nl > 257 && !widths[nl - 1]) nl--;
  while (nd > 1 && !widths[286 + nd - 1]) nd--;
  const n = nl + nd, seq = new Uint8Array(n);
  seq.set(widths.subarray(0, nl));
  seq.set(widths.subarray(286, 286 + nd), nl);
  const cost = new Uint16Array(n + 1), code = new Uint16Array(n), span = new Uint8Array(n);
  let best;
  for (let iteration = 0; iteration < 5; iteration++) {
    let run = 1;
    for (let i = n - 1; i >= 0; i--) {
      const v = seq[i];
      run = v === seq[i + 1] ? run + 1 : 1;
      let bits = prices[v] + cost[i + 1], choice = v, size = 1;
      if (run >= 3) {
        for (let s = 16; s <= 18; s++) {
          if (s === 16 ? v !== seq[i - 1] : v !== 0) continue;
          const low = s === 18 ? 11 : 3;
          const high = Math.min(run, s === 16 ? 6 : s === 17 ? 10 : 138);
          const price = prices[s] + runExtra(s);
          for (let l = low; l <= high; l++) {
            const candidate = price + cost[i + l];
            if (candidate < bits) {
              bits = candidate;
              choice = s | (l - low) << 5;
              size = l;
            }
          }
        }
      }
      cost[i] = bits;
      span[i] = size;
      code[i] = choice;
    }
    const counts = new Uint16Array(19);
    for (let i = 0; i < n; i += span[i]) counts[code[i] & 31]++;
    const cl = huffman(counts, 7);
    let nc = 19;
    while (nc > 4 && !cl[permutation[nc - 1]]) nc--;
    let bits = 14 + 3 * nc;
    for (let i = 0; i < 19; i++) bits += counts[i] * (cl[i] + runExtra(i));
    if (best && bits >= best.bits) break;
    const runs = [];
    for (let i = 0; i < n; i += span[i]) runs.push(code[i]);
    best = {bits, runs, nl, nd, nc, cl};
    prices = Uint8Array.from(cl, x => x || 6);
  }
  return best;
}

function dataBits(freq, widths) {
  let bits = 3;
  for (let i = 0; i < freq.length; i++) bits += freq[i] * (widths[i] + extra[i]);
  return bits;
}

function plan(tokens, freq, widths) {
  const dynamic = header(widths), dynamicBits = dataBits(freq, widths) + dynamic.bits;
  const fixedBits = dataBits(freq, fixed);
  return fixedBits <= dynamicBits ? {tokens, bits: fixedBits, widths: fixed} :
    {tokens, bits: dynamicBits, widths, dynamic};
}

// Price the data and its tree together. At each run boundary keep the
// cheapest prefix for each difference in occupied slots at the deepest
// level, relative to the old tree. Start and finish at zero difference
// to preserve the Kraft sum. The original widths always fit the band.
function shape(widths, freq, prices, a, b, pass) {
  const deepest = Math.max(...widths.subarray(a, b));
  if (deepest <= 1) return;
  const low = Math.max(1, deepest - (pass ? 6 : 5));
  const high = Math.min(15, deepest + (pass === 2 ? 1 : 0));
  const slots = w => w ? 1 << (high - w) : 0;
  const radius = pass ? 96 : 48, stride = 2 * radius + 1;
  const maxRun = pass ? 19 : 13;

  // An unused symbol between two adjustable widths can get a code
  // without changing the payload. Allow gaps of one, then two symbols.
  const active = new Uint8Array(widths.length);
  let previous = -1;
  for (let i = a; i < b; i++) {
    if (!freq[i]) continue;
    if (widths[i] >= low) {
      const bridge = active[previous] && i - previous <= (pass ? 3 : 2);
      active.fill(1, bridge ? previous : i, i + 1);
    }
    previous = i;
  }

  const costs = new Int32Array((b - a + 1) * stride).fill(1 << 28);
  const path = new Uint16Array(costs.length);
  costs[radius] = 0;
  for (let i = a; i < b; i++) {
    const row = (i - a + 1) * stride;
    if (!active[i]) {
      costs.copyWithin(row, row - stride, row);
      continue;
    }
    let quota = 0, count = 0;
    for (let r = 1; r <= maxRun && active[i + 1 - r]; r++) {
      const j = i + 1 - r;
      count += freq[j];
      quota += slots(widths[j]);
      const prev = row - r * stride;
      const first = r === 1 && !count ? 0 : low;
      for (let w = first; w <= high; w = w ? w + 1 : low) {
        // After the first literal, each code 16 covers 3..6 copies.
        let bits = r * prices[w];
        for (let n = 1; 3 * n < r; n++)
          bits = Math.min(bits, Math.max(1, r - 6 * n) * prices[w] + n * (prices[16] + 2));
        bits += count * w;
        const change = r * slots(w) - quota;
        const end = Math.min(stride, stride - change);
        for (let k = Math.max(0, -change); k < end; k++) {
          const index = row + k + change;
          const cost = costs[prev + k] + bits;
          if (cost < costs[index]) {
            costs[index] = cost;
            path[index] = r * 16 + w;
          }
        }
      }
    }
  }
  let k = radius;
  for (let i = b; i > a;) {
    const step = path[(i - a) * stride + k], w = step & 15;
    if (!step) {
      i--;
      continue;
    }
    for (let r = step >> 4; r; r--) {
      k += slots(widths[--i]) - slots(w);
      widths[i] = w;
    }
  }
}

// Only refine final dynamic blocks. Widen the search and reprice from
// each winner. Consider both alphabets separately and together, since
// they share the code-length tree. Always compare actual emitted bits.
function refine(block) {
  const freq = tally(block.tokens);
  let best = block;
  function offer(widths) {
    const trial = plan(block.tokens, freq, widths);
    if (trial.bits < best.bits) best = trial;
  }
  for (let pass = 0; pass < 3; pass++) {
    const original = best.widths, widths = original.slice();
    const prices = Uint8Array.from(best.dynamic.cl, w => w || 6);
    shape(widths, freq, prices, 0, 286, pass);
    offer(widths.slice());
    shape(widths, freq, prices, 286, 316, pass);
    offer(widths);
    const distance = original.slice();
    distance.set(widths.subarray(286), 286);
    offer(distance);
  }
  // Restart the header search with different prices for zeroes and
  // repeated widths to escape local minima of the run and tree costs.
  for (const [zero, repeat, literal] of [[1, 7, 3], [2, 5, 3], [4, 7, 2], [1, 1, 4], [6, 8, 1]]) {
    const prices = new Uint8Array(19).fill(literal);
    prices[0] = zero;
    prices[16] = repeat;
    const dynamic = header(best.widths, prices);
    if (dynamic.bits < best.dynamic.bits)
      best = {...best, bits: best.bits - best.dynamic.bits + dynamic.bits, dynamic};
  }
  return best;
}

// Encourage runs of equal widths among similar low-frequency symbols.
// The original counts still decide which complete block wins.
function smooth(freq, threshold) {
  const result = freq.slice();
  for (const [a, b] of [[0, 286], [286, 316]]) {
    for (let i = a; i < b;) {
      let j = i + 1, total = freq[i];
      if (total) {
        while (j < b && freq[j] &&
               Math.abs(freq[j] - total / (j - i)) <= threshold + total / (j - i) / 5)
          total += freq[j++];
        if (j - i >= 4) result.fill(Math.round(total / (j - i)), i, j);
      }
      i = j;
    }
  }
  return result;
}

function optimize(matcher, a, b, tokens) {
  const rounds = 18;
  let freq = tally(tokens), widths = makeTree(freq);
  let best = plan(tokens, freq, widths);
  for (let i = 0; i < rounds; i++) {
    const weight = i < rounds - 3 ? 0 : i === rounds - 3 ? 0.5 : 1;
    const next = parse(matcher, a, b, prices(freq, widths, weight));
    const updated = tally(next);
    if (freq.every((value, j) => value === updated[j])) {
      if (weight === 1) break;
      if (!weight) i = rounds - 4;
      continue;
    }
    freq = updated;
    widths = makeTree(freq);
    const candidate = plan(next, freq, widths);
    if (candidate.bits < best.bits) best = candidate;
  }
  if (!best.dynamic || b - a < 2048) {
    const path = parse(matcher, a, b, fixed), bits = dataBits(tally(path), fixed);
    if (bits < best.bits) best = {tokens: path, bits, widths: fixed};
  }
  return smoothed(best);
}

function smoothed(best) {
  const freq = tally(best.tokens);
  for (const threshold of [1, 3, 5]) {
    const candidate = plan(best.tokens, freq, makeTree(smooth(freq, threshold)));
    if (candidate.bits < best.bits) best = candidate;
  }
  return best;
}

// Missing codes are unusable. Optionally settle equal-bit paths with
// quantized entropy. Up to 2^20 bytes use at most 2^20 symbols, so all
// perturbations together cost < 1 bit and fit exactly in a double.
function strictPrices(block, tie) {
  const ideal = tie && prices(tally(block.tokens), null, 0, true);
  return Float64Array.from(block.widths, (w, i) =>
    w ? w + (tie ? Math.round(16 * ideal[i]) / 2 ** 29 : 0) : Infinity);
}

// A reparse can be cheaper under the existing header. Retain that
// option even when rebuilding would choose a different tree.
function fit(tokens, original) {
  const freq = tally(tokens);
  let best = plan(tokens, freq, makeTree(freq));
  if (original.dynamic && freq.every((n, i) => !n || original.widths[i])) {
    const bits = dataBits(freq, original.widths) + original.dynamic.bits;
    if (bits < best.bits) best = {...original, tokens, bits};
  }
  return smoothed(best);
}

function polish(matcher, a, b, best) {
  for (let i = 0; i < 4 && best.dynamic; i++) {
    const candidate = fit(parse(matcher, a, b, strictPrices(best, i > 0)), best);
    if (candidate.bits < best.bits) best = candidate;
    else if (i) break;
  }
  return best;
}

function explore(matcher, a, b, start) {
  if (!start.dynamic) return start;
  let best = start;
  const initial = tally(start.tokens);
  // Vary short matches and rare symbols. Allow two settling passes.
  for (const trial of [0, 1, -1, 2, -2]) {
    const mode = Math.abs(trial), direction = Math.sign(trial);
    let price = prices(initial, start.widths, mode ? 0.5 : 0, true);
    if (mode === 1) {
      price[257] += direction;
      price[258] += 0.5 * direction;
    } else if (mode) {
      for (let i = 0; i < initial.length; i++) {
        const n = initial[i];
        const delta = n <= 2 ? 2 / (n || 1) : 0;
        price[i] = Math.max(1, price[i] + direction * delta);
      }
    }
    let previous = initial;
    for (let i = 0; i < 3; i++) {
      const tokens = parse(matcher, a, b, price), freq = tally(tokens);
      if (freq.every((n, j) => n === previous[j])) break;
      const widths = makeTree(freq);
      const candidate = plan(tokens, freq, widths);
      if (candidate.bits < best.bits) best = candidate;
      if (i < 2) price = prices(freq, widths, i ? 0.75 : 0, true);
      previous = freq;
    }
  }
  return best === start ? best : polish(matcher, a, b, smoothed(best));
}

// Coarse global partition of the seed parse, followed by local refinement
// at token boundaries. Account for extra bits and a separate distance tree.
function partition(tokens, pos) {
  const stride = 192;
  const n = tokens.length;
  if (n <= stride) return [[0, n]];
  const log = new Float64Array(n + 2);
  const extras = new Uint32Array(n + 1), fixedSize = new Uint32Array(n + 1);
  for (let i = 1; i < log.length; i++) log[i] = i * Math.log2(i);
  for (let i = 0; i < n; i++) {
    const token = tokens[i], s = symbol(token), d = 286 + (token >>> 24);
    extras[i + 1] = extras[i] + extra[s] + (token < 256 ? 0 : extra[d]);
    fixedSize[i + 1] = fixedSize[i] + fixed[s] + (token < 256 ? 0 : 5);
  }
  function advance(freq, a, b) {
    for (let i = a; i < b; i++) {
      const token = tokens[i];
      freq[symbol(token)]++;
      if (token >= 256) freq[286 + (token >>> 24)]++;
    }
  }
  function skew(total, peak) {
    return peak * 2 > total ? total - log[total] + log[peak] + log[total - peak] : 0;
  }
  let baseCost, headerCost, ceiling;
  function weighted(scale) {
    return Math.min(baseCost + scale * headerCost, ceiling);
  }
  function estimate(a, b, left, right, scale = 1) {
    const literalCount = b - a + 1, bytes = pos[b] - pos[a];
    let bits = log[literalCount], used = 0, gaps = 0, peak = 1, dist = 0, distPeak = 0;
    let zero = 0;
    for (let i = 0; i < 286; i++) {
      const f = i === 256 ? 1 : right[i] - left[i];
      if (f) {
        bits -= log[f];
        peak = Math.max(peak, f);
        used++;
        if (zero) gaps += zero > 10 ? 10 : zero >= 3 ? 6 : zero * 3;
        zero = 0;
      } else zero++;
    }
    for (let i = 286; i < 316; i++) {
      const f = right[i] - left[i];
      if (f) {
        bits -= log[f];
        dist += f;
        distPeak = Math.max(distPeak, f);
        used++;
      }
    }
    bits += log[dist] + skew(literalCount, peak) + skew(dist, distPeak);
    const tail = extras[b] - extras[a];
    headerCost = 65 + used * 2.65 + gaps;
    baseCost = bits + (literalCount + dist) * 0.032 + tail;
    ceiling = Math.min(fixedSize[b] - fixedSize[a] + 10 + tail,
                       8 * bytes + 40 * Math.ceil(bytes / 65535));
    return weighted(scale);
  }
  const blocks = Math.ceil(n / stride);
  const prefix = [new Uint32Array(316)];
  // A cheap header favors small blocks. An expensive one favors merging.
  // All searches share the histogram scan. The true bit cost decides later.
  const searches = [1, 0.63, 1.42].map(scale => ({scale, best: new Float64Array(blocks + 1),
                                        prev: new Uint32Array(blocks + 1)}));
  for (let j = 1; j <= blocks; j++) {
    const b = Math.min(j * stride, n), right = prefix[j - 1].slice();
    advance(right, (j - 1) * stride, b);
    prefix.push(right);
    estimate(0, b, prefix[0], right);
    for (const {scale, best} of searches) best[j] = weighted(scale);
    // Sample widely separated boundaries less densely.
    for (let i = j - 1; i > 0 && j - i <= 512; i -= j - i < 96 ? 1 : 8) {
      estimate(i * stride, b, prefix[i], right);
      for (const {scale, best, prev} of searches) {
        const cost = best[i] + weighted(scale);
        if (cost < best[j]) {
          best[j] = cost;
          prev[j] = i;
        }
      }
    }
  }
  function upto(k) {
    const base = Math.floor(k / stride), f = prefix[base].slice();
    advance(f, base * stride, k);
    return f;
  }
  return searches.map(({prev, scale}) => {
    const cuts = [n];
    for (let i = prev[blocks]; i > 0; i = prev[i]) cuts.push(i * stride);
    cuts.push(0);
    cuts.reverse();
    for (let j = 1; j + 1 < cuts.length; j++) {
      const a = cuts[j - 1], b = cuts[j + 1], left = upto(a), right = upto(b);
      let low = estimate(a, b, left, right, scale), split = 0;
      for (const [radius, step] of [[stride, 8], [8, 1]]) {
        const center = split || cuts[j];
        const start = Math.max(a + 1, center - radius), stop = Math.min(b - 1, center + radius);
        const middle = upto(start);
        for (let k = start; k <= stop; k += step) {
          const cost = estimate(a, k, left, middle, scale) + estimate(k, b, middle, right, scale);
          if (cost < low) {
            low = cost;
            split = k;
          }
          if (k + step <= stop) advance(middle, k, k + step);
        }
      }
      if (split) cuts[j] = split;
      else cuts.splice(j--, 1);
    }
    return cuts;
  });
}

function storedBits(length, begin) {
  return length * 8 + Math.ceil(length / 65535) * 40 - 5 + ((5 - begin) & 7);
}

function endpoint(begin, {a, b, plan}) {
  return begin + Math.min(plan.bits, storedBits(b - a, begin));
}

// Fix each block's alphabet, but allow a cut between any pair of input
// bytes. The two headers and end markers cost the same at every cut.
// The strict pass keeps both trees feasible. A second pass proposes
// relocations needing new symbols. Each proposal competes on actual bits.
function movePair(matcher, blocks, index, begin, soft) {
  const left = blocks[index], right = blocks[index + 1];
  const {a, b: old} = left, {b} = right;
  const middle = endpoint(begin, left), end = endpoint(middle, right);
  const rawL = storedBits(old - a, begin) <= left.plan.bits;
  const rawR = storedBits(b - old, middle) <= right.plan.bits;
  if (rawL && rawR) return;
  const model = p => soft ? prices(tally(p.tokens), p.widths, 0.5, true) : strictPrices(p, true);
  const {cost, step} = matcher;
  const r = rawR ? fixed : model(right.plan);
  if (rawR) {
    // Apart from rounding the final endpoint, stored cost is additive.
    // Minimizing this sum also minimizes its monotone byte rounding.
    for (let i = a + 1; i < b; i++)
      cost[i] = 8 * (b - i) + 40 * Math.ceil((b - i) / 65535);
  } else solve(matcher, a + 1, b, r);
  let k = a;
  if (rawL) {
    let best = Infinity;
    for (let i = a + 1; i < b; i++) {
      const score = storedBits(i - a, begin) + cost[i];
      if (score < best) {
        best = score;
        k = i;
      }
    }
  } else {
    solve(matcher, a, b, model(left.plan), true);
    if (!Number.isFinite(cost[a])) throw new Error('Unreachable gzip split.');
    while (k < b && step[k] !== 256) k += step[k] < 256 ? 1 : (step[k] >>> 15) & 511;
  }
  if (k === old) return;
  if (k <= a || k >= b) throw new Error('Empty gzip split.');
  const first = rawL ? parse(matcher, a, k, fixed) : path(step, a, k);
  const second = parse(matcher, k, b, r);
  const l = {a, b: k, plan: polish(matcher, a, k, fit(first, left.plan))};
  const h = {a: k, b, plan: polish(matcher, k, b, fit(second, right.plan))};
  if (endpoint(endpoint(begin, l), h) < end) {
    blocks[index] = l;
    blocks[index + 1] = h;
  }
}

function moveCuts(matcher, blocks, begin, soft) {
  // Two disjoint rounds cover each neighboring pair. Every round has
  // at most one chunk of source per scan, even if cuts move far.
  for (const parity of [0, 1]) {
    let prefix = begin;
    for (let i = 0; i < blocks.length; i++) {
      if ((i & 1) === parity && i + 1 < blocks.length)
        movePair(matcher, blocks, i, prefix, soft);
      prefix = endpoint(prefix, blocks[i]);
    }
  }
}

// Each block sees the same preceding 32 KiB of input whichever route
// reaches its start. Shortest prefixes dominate even with padding, since
// rounding the ending bit position up to a byte boundary is monotone.
function chooseBlocks(matcher, tokens, pos, partitions, begin) {
  const edges = new Map(), best = new Map([[0, {bits: begin}]]);
  for (const cuts of partitions) {
    for (let i = 1; i < cuts.length; i++) {
      const v = cuts[i];
      if (!edges.has(v)) edges.set(v, new Set());
      edges.get(v).add(cuts[i - 1]);
    }
  }
  const points = [0, ...Array.from(edges.keys()).sort((a, b) => a - b)];
  for (let i = 1; i < points.length; i++) {
    const v = points[i], sources = edges.get(v);
    sources.add(points[i - 1]);
    if (i > 1) sources.add(points[i - 2]);
    let winner;
    for (const u of sources) {
      const a = pos[u], b = pos[v], previous = best.get(u);
      const plan = optimize(matcher, a, b, tokens.subarray(u, v));
      const bits = previous.bits + Math.min(plan.bits, storedBits(b - a, previous.bits));
      if (!winner || bits < winner.bits) winner = {a, b, plan, bits, previous};
    }
    best.set(v, winner);
  }
  const blocks = [];
  for (let block = best.get(tokens.length); block.previous; block = block.previous)
    blocks.push(block);
  return blocks.reverse();
}

function codes(widths) {
  const next = new Uint16Array(16), output = new Uint16Array(widths.length);
  for (const width of widths) if (width) next[width]++;
  let base = 0;
  for (let i = 1; i < next.length; i++) {
    const count = next[i];
    next[i] = base;
    base = (base + count) << 1;
  }
  for (let i = 0; i < widths.length; i++) {
    if (!widths[i]) continue;
    let v = next[widths[i]]++, bits = 0;
    for (let j = 0; j < widths[i]; j++) {
      bits = (bits << 1) | (v & 1);
      v >>>= 1;
    }
    output[i] = bits;
  }
  return output;
}

class Writer {
  constructor(length) {
    // A block is always bounded by its stored cost. Grow if many small
    // blocks require more than the initial headroom.
    this.output = new Uint8Array(length + Math.ceil(length / 65535) * 5 + 1024);
    this.output.set([31, 139, 8, 0, 0, 0, 0, 0, 2, 3]);
    this.bits = 80;
  }
  write(value, size) {
    const index = Math.floor(this.bits / 8);
    value <<= this.bits & 7;
    this.output[index] |= value;
    this.output[index + 1] |= value >>> 8;
    this.output[index + 2] |= value >>> 16;
    this.bits += size;
  }
  block(plan, source, last) {
    const begin = this.bits;
    const stored = storedBits(source.length, begin);
    const limit = Math.ceil((begin + stored) / 8) + 32;
    if (limit > this.output.length) {
      const expanded = new Uint8Array(Math.max(limit + 4096, Math.ceil(this.output.length * 1.0625)));
      expanded.set(this.output);
      this.output = expanded;
    }
    if (source.length && stored <= plan.bits) {
      for (let i = 0; i < source.length; i += 65535) {
        const slice = source.subarray(i, i + 65535);
        this.write(last && i + slice.length === source.length ? 1 : 0, 3);
        this.bits = Math.ceil(this.bits / 8) * 8;
        this.write(slice.length, 16);
        this.write(65535 - slice.length, 16);
        this.output.set(slice, this.bits / 8);
        this.bits += slice.length * 8;
      }
      return;
    }
    const {dynamic, tokens, widths} = plan;
    this.write((last ? 1 : 0) | (dynamic ? 4 : 2), 3);
    if (dynamic) {
      const {nl, nd, nc, cl, runs} = dynamic, enc = codes(cl);
      this.write(nl - 257, 5);
      this.write(nd - 1, 5);
      this.write(nc - 4, 4);
      for (let i = 0; i < nc; i++) this.write(cl[permutation[i]], 3);
      for (const token of runs) {
        const s = token & 31;
        this.write(enc[s], cl[s]);
        if (s >= 16) this.write(token >>> 5, runExtra(s));
      }
    }
    const lit = codes(dynamic ? widths.subarray(0, 286) : fixedL);
    const dist = codes(dynamic ? widths.subarray(286) : fixedD);
    for (const token of tokens) {
      const s = symbol(token);
      this.write(lit[s], widths[s]);
      if (token >= 256) {
        const l = (token >>> 15) & 511, d = (token & 32767) + 1, dc = token >>> 24;
        this.write(l - lengthBase[s - 257], extra[s]);
        this.write(dist[dc], widths[286 + dc]);
        this.write(d - distanceBase[dc], extra[286 + dc]);
      }
    }
    this.write(lit[256], widths[256]);
    if (this.bits !== begin + plan.bits) throw new Error('inconsistent gzip block size');
  }
  finish(bytes) {
    const size = Math.ceil(this.bits / 8);
    const footer = new DataView(this.output.buffer, size, 8);
    footer.setUint32(0, crc32(bytes), true);
    footer.setUint32(4, bytes.length, true);
    return Buffer.from(this.output.subarray(0, size + 8));
  }
}

export function gzipImage(bytes) {
  if (typeof bytes === 'string') bytes = Buffer.from(bytes);
  if (!(bytes instanceof Uint8Array) || bytes.length > 0xffffffff)
    throw new TypeError('Expected image bytes or source text.');
  const chunk = 1 << 20;
  const writer = new Writer(bytes.length);
  if (!bytes.length) writer.block({tokens: [], bits: 10, widths: fixed}, bytes, true);
  for (let base = 0; base < bytes.length; base += chunk) {
    const end = Math.min(base + chunk, bytes.length);
    const matcher = matches(bytes, base, end);
    const tokens = seed(matcher, end - base), pos = offsets(tokens);
    const cuts = partition(tokens, pos);
    const blocks = chooseBlocks(matcher, tokens, pos, cuts, writer.bits);
    for (const block of blocks) {
      const {a, b} = block;
      block.plan = polish(matcher, a, b, block.plan);
      block.plan = explore(matcher, a, b, block.plan);
    }
    moveCuts(matcher, blocks, writer.bits, false);
    moveCuts(matcher, blocks, writer.bits, true);
    for (let {a, b, plan} of blocks) {
      // Reprice matches under the revised widths while keeping the new
      // header available. Stored blocks need no further search.
      if (plan.dynamic && plan.bits < storedBits(b - a, writer.bits))
        plan = polish(matcher, a, b, refine(plan));
      writer.block(plan, bytes.subarray(base + a, base + b), base + b === bytes.length);
    }
  }
  let result = writer.finish(bytes);
  // Keep the existing zlib choices as an upper bound, including for
  // already-compressed or unusually small inputs.
  for (const memLevel of [8, 6, 7]) {
    const candidate = gzipSync(bytes, {level: 9, memLevel});
    if (candidate.length < result.length) result = candidate;
  }
  // Check before replacing a saved image on disk.
  if (!gunzipSync(result, {maxOutputLength: Math.max(bytes.length, 1)}).equals(bytes))
    throw new Error('Image did not round-trip through gzip.');
  return result;
}
