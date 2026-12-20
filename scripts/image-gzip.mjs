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

function prices(freq, tree, weight = 0) {
  const result = new Float64Array(316);
  for (const [a, b] of [[0, 286], [286, 316]]) {
    let total = 0;
    for (let i = a; i < b; i++) total += freq[i];
    for (let i = a; i < b; i++) {
      const ideal = Math.max(1, Math.log2(Math.max(1, total) / (freq[i] || 0.5)));
      result[i] = tree?.[i] ? (1 - weight) * ideal + weight * tree[i] : ideal;
    }
  }
  return result;
}

// Solve the shortest path backwards. Descending record lengths provide
// the cheapest known distance for each interval of feasible lengths.
function parse({bytes, offset, starts, list, cost, step}, start, end, price) {
  const lenCost = new Float64Array(259), distCost = new Float64Array(30);
  for (let l = 3; l <= 258; l++) lenCost[l] = price[lengths[l]] + extra[lengths[l]];
  for (let d = 0; d < 30; d++) distCost[d] = price[286 + d] + extra[286 + d];
  cost[end] = 0;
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
    cost[i] = best;
    step[i] = chosen;
  }
  let used = 0;
  for (let i = start; i < end;) {
    const token = step[i];
    step[start + used++] = token;
    i += token < 256 ? 1 : (token >>> 15) & 511;
  }
  return step.slice(start, start + used);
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
function header(widths) {
  let nl = 286, nd = 30;
  while (nl > 257 && !widths[nl - 1]) nl--;
  while (nd > 1 && !widths[286 + nd - 1]) nd--;
  const n = nl + nd, seq = new Uint8Array(n);
  seq.set(widths.subarray(0, nl));
  seq.set(widths.subarray(286, 286 + nd), nl);
  const cost = new Uint16Array(n + 1), code = new Uint16Array(n), span = new Uint8Array(n);
  let prices = new Uint8Array(19).fill(4), best;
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
  freq = tally(best.tokens);
  for (const threshold of [1, 3, 5]) {
    const candidate = plan(best.tokens, freq, makeTree(smooth(freq, threshold)));
    if (candidate.bits < best.bits) best = candidate;
  }
  return best;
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
    for (const {a, b, plan} of chooseBlocks(matcher, tokens, pos, cuts, writer.bits))
      writer.block(plan, bytes.subarray(base + a, base + b), base + b === bytes.length);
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
