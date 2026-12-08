import {readFileSync} from 'node:fs';

const read = path => readFileSync(new URL(path, import.meta.url), 'utf8');
const parts = read('./miriclj-cases.clj').split(/^;; @section ([\w-]+)\n/gmu);
const sections = new Map();
for (let i = 1; i < parts.length; i += 2) sections.set(parts[i], parts[i + 1]);

function source(names, substitutions = {}) {
  const text = names.map(name => {
    if (!sections.has(name)) throw Error('Missing fixture section ' + name);
    return sections.get(name);
  }).join('\n');
  return text.replace(/\{\{([\w-]+)\}\}/gu, (_, token) => {
    if (!Object.hasOwn(substitutions, token)) throw Error('Missing fixture input ' + token);
    return substitutions[token];
  }) + '\n0\n';
}

function letGo(name, input, expected, checker = 'scalar-check') {
  const provenance = 'let-go/benchmark/' + name + '.clj';
  const body = read('../miriclj/benchmarks/' + provenance);
  return {name, input, expected, provenance, source: source(['expression', checker], {body})};
}

function lookup(size, hit) {
  const queries = 128;
  let expected = 0;
  for (let i = 0; i < queries; i++) {
    const key = (i * 4093) % size;
    expected += hit ? key * key : -1;
  }
  return {
    name: 'lookup-' + size + (hit ? '-hit' : '-miss'),
    input: queries + (hit ? ' hits' : ' misses') + ' in ' + size + ' entries',
    expected, provenance: 'Derived from let-go square map',
    source: source(['lookup', 'scalar-check'], {size, queries, offset: hit ? 0 : size}),
  };
}

const ledgerPath = 'miriclj/examples/ledger.clj';
const postTransfer = read('../' + ledgerPath).match(/^[\s\S]+?(?=^\(let \[opening)/mu);
if (!postTransfer) throw Error('Cannot locate ledger posting function');

const fingerhutPath = 'clojure-benchmarks/cljexprs/src/cljexprs/core.clj';
const fingerhut = read('../miriclj/benchmarks/' + fingerhutPath).match(
  /^\s*\(benchmark \[v13 (\[[^\]\n]+\])\]\s*(\(count \(into #\{\} v13\)\))\)/mu);
if (!fingerhut) throw Error('Cannot locate Fingerhut 13-string set expression');

const million = 1000000;
const sum = million * (million - 1) / 2;
const entries = 192;

export const cases = [
  letGo('loop-recur', million, sum),
  letGo('reduce', million, sum),
  letGo('persistent-map', 10000, 10000, 'map-check'),
  ...[8, 9, 10000].flatMap(size => [lookup(size, true), lookup(size, false)]),
  {name: 'ledger', input: entries + ' transfers', expected: entries + 1, provenance: ledgerPath,
    source: source(['ledger'], {'post-transfer': postTransfer[0], entries})},
  {name: 'fingerhut-set', input: '13 distinct strings', expected: 13, provenance: fingerhutPath,
    source: source(['fingerhut', 'scalar-check'], {strings: fingerhut[1], expression: fingerhut[2]})},
  {name: 'vector-reduce', input: million, expected: sum, provenance: 'Derived prebuilt vector diagnostic',
    source: source(['vector-reduce', 'scalar-check'])},
  {name: 'sequence-walk', input: million, expected: sum, provenance: 'Derived fresh range walk diagnostic',
    source: source(['sequence-walk', 'scalar-check'])},
  ...[false, true].map(retained => {
    const size = 10000;
    const sections = retained ? ['retained-range', 'range-reuse'] : ['range-reuse'];
    return {name: retained ? 'realized-range' : 'fresh-range', input: size,
      expected: size * (size - 1) / 2, provenance: 'Derived range realization diagnostic',
      source: source([...sections, 'scalar-check'], {size, input: retained ? 'saved-range' : '(range ' + size + ')'})};
  }),
];
