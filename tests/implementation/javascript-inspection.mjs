// Adapter cases that need direct control over traps or the chunk consumer.
import assert from 'node:assert/strict';
import {types} from 'node:util';
import {javascriptInspection} from '../../scripts/javascript-inspection.mjs';

const transfer = {};
const node = javascriptInspection(types.isProxy, error => error === transfer);
const browser = javascriptInspection(() => false, error => error === transfer);
const full = {full: true, level: Infinity, length: Infinity, stringLength: Infinity, width: 80, start: 0};
function render(value, options, adapter = node) {
  const parts = [...adapter.pretty(value, {...full, ...options})];
  assert.ok(parts.every(s => s.isWellFormed()));
  return parts.join('');
}

const cycle = {first: 1, second: 2};
cycle.self = cycle;
// Width counts Lisp characters, even though string truncation uses UTF-16.
const unicode = '#js ["😀" 2]';
assert.equal(render(['😀', 2], {clj: true, width: [...unicode].length}), unicode);
assert.equal(render(cycle, {width: 32}), `#<JS:VALUE
  #1=(Object
       "first" 1
       "second" 2
       "self" #1#)>`);
assert.equal(render([cycle, cycle], {clj: true, width: 32}), `#js [#2=#js {"first" 1
             "second" 2
             "self" #2#}
     #2#]`);
const typed = new Uint8Array([100, 200, 255, 128, 150]);
assert.equal(render(typed, {clj: true, width: 34}), `#js/Uint8Array [100
                200
                255
                128
                150]`);
assert.equal(render(typed, {clj: true, width: 16}), `#js/Uint8Array [
        100
        200
        255
        128
        150]`);

let reads = 0;
function forbidden() { reads++; throw new Error('unexpected user operation'); }
const object = Object.create({get constructor() { return forbidden(); }});
const symbol = Symbol('odd\ud800');
Object.defineProperties(object, {
  [symbol]: {enumerable: true, value: 'A😀B', writable: true},
  secret: {enumerable: true, get: forbidden},
  [Symbol.toStringTag]: {get: forbidden}, [Symbol.iterator]: {get: forbidden},
  [Symbol.toPrimitive]: {value: forbidden}, toJSON: {value: forbidden}
});
assert.equal(node.summary(object), 'Object');
const original = node.page(object, 0, 5).rows.find(row => row.key === symbol);
assert.equal(original.value, 'A😀B');
assert.match(original.label, /odd\\uD800/u);
assert.match(render(object, {hidden: true, prototype: true, stringLength: 2}), /"A" #<truncated, length 4>/u);
object[symbol] = 'new';
assert.equal(original.value, 'A😀B');
assert.equal(node.page(object, 0, 5).rows.find(row => row.key === symbol).value, 'new');
const map = new Map([[object, undefined]]);
map.entries = forbidden;
map[Symbol.iterator] = forbidden;
Object.defineProperty(map, 'size', {get: forbidden});
const row = node.page(map, 0, 1).rows[0];
assert.equal(row.key, object);
assert.ok(Object.hasOwn(row, 'value') && row.value === undefined);
assert.match(render(map), /undefined/u);

const proxy = new Proxy({}, {ownKeys: forbidden, getPrototypeOf: forbidden, get: forbidden});
node.page(proxy, 0, 10);
render(proxy);
assert.equal(reads, 0);
assert.match(render(proxy, {}, browser), /inaccessible/u);
const interrupted = new Proxy({}, {ownKeys() { throw transfer; }});
assert.throws(() => render(interrupted, {}, browser), cause => cause === transfer);
assert.throws(() => browser.page(interrupted, 0, 1), cause => cause === transfer);

let enumerated = false;
const array = new Array(10000000);
array[array.length - 1] = 'last';
const sparse = new Proxy(array, {ownKeys() { enumerated = true; throw Error(); }});
assert.equal(browser.summary(sparse), 'Array(' + array.length + ')');
assert.equal(browser.page(sparse, array.length - 1, 1).rows[0].value, 'last');
assert.match(render(sparse, {full: false, length: 1}, browser), /#<hole> \.\.\./u);
assert.equal(enumerated, false);

// Every reference must have a definition even when an opener completes
// a streaming block. Exercise both syntaxes and multi-chunk strings.
let chain = 'deep-end';
for (let i = 0; i < 12000; i++) {
  chain = [chain];
  chain.push(chain);
}
for (const clj of [false, true]) {
  const text = render(chain, {clj});
  const definitions = new Set([...text.matchAll(/#(\d+)=/gu)].map(match => match[1]));
  for (const [, id] of text.matchAll(/#(\d+)#/gu)) assert.ok(definitions.has(id), id);
  assert.match(text, /deep-end/u);
  const clipped = render(chain, {clj, full: false});
  assert.doesNotMatch(clipped, /deep-end/u);
  assert.match(clipped, /\.\.\./u);
  assert.equal(clipped.split(clj ? '[' : '(').length, clipped.split(clj ? ']' : ')').length);
}
const long = '😀'.repeat(20000);
assert.ok(render(long).includes(long));
const interruptedPrint = browser.pretty([long, interrupted], full);
assert.ok(interruptedPrint.next().value);
interruptedPrint.return();
assert.match(render({ready: true}), /"ready" true/u);
console.log('JavaScript adapter inspection passed');
