// The parent bounds each namespace independently, even if a Wasm call never yields.
import fs from 'node:fs/promises';
import assert from 'node:assert/strict';
import {once} from 'node:events';
import {openNodeSession} from '../node.mjs';
import {namespaceInventory} from './suite-inventory.mjs';
import {account} from './suite-report.mjs';

const [site, mode] = process.argv.slice(2);
const [{suite, fixture, asyncSources}] = await once(process, 'message');
const upstream = new URL('../upstream/test/', import.meta.url);
const quote = text => '"' + text.replace(/["\\]/gu, '\\$&') + '"';
const classSites = (file, sites) => "'(" + sites.map(({line, column}) =>
  '(' + quote('/' + file) + ' ' + line + ' ' + column + ')').join(' ') + ')';
let receive = event => process.send({event});
const session = await openNodeSession({site, imports: {miricljSuite: {event: event => receive(event)}}});
process.once('disconnect', () => session.close());
const evaluate = async text => (await session.vm.evaluateAsync(text, {eof: true})).output.trim();
session.vm.mountFile('/suite.lisp', Buffer.from(suite));
const ready = await evaluate('(progn (load "/suite.lisp") (setq miriclj::*suite-live-events* t) (miriclj::install-suite-adapter))');
if (!ready.endsWith(':SUITE-READY')) throw new Error(ready);
// A partial load must preserve registrations and a throwing assertion must
// leave the next assertion executable. Exercise both on this actual guest.
const harness = 'suite-soundness.clj';
const inventory = namespaceInventory(fixture, harness);
assert.deepEqual(inventory.tests.map(t => [t.name, t.active]), [['mixed', true], ['empty', true], ['adapter', true], ['foreign', false]]);
session.vm.mountFile('/' + harness, Buffer.from(fixture));
const observations = [], send = receive;
receive = event => observations.push(event);
try {
  assert.match(await evaluate(`(miriclj::run-suite "/suite-soundness.clj" :${mode} nil nil ${classSites(harness, inventory.hostClassAssertions)})`), /:SUITE-COMPLETED$/);
} finally {receive = send;}
const report = account(inventory, observations);
const mixed = report.tests.find(t => t.name === 'mixed');
assert.equal(report.platformAssertions.length, 1);
const hostEvent = observations.find(([type]) => type === 'host-class');
assert.ok(account(inventory, observations.filter(e => e !== hostEvent)).problems.some(p => p.type === 'unobserved-platform-assertion'));
assert.ok(account(inventory, [...observations, hostEvent]).problems.some(p => p.type === 'unverified-platform-assertion'));
assert.deepEqual([mixed.registered, mixed.executions, mixed.assertions, mixed.failures, mixed.errors], [1, 1, 3, 1, 1]);
assert.equal(report.guards[0].status, 'supported');
const adapter = report.tests.find(t => t.name === 'adapter');
assert.equal(adapter.status, 'passed', JSON.stringify(report.diagnostics));
assert.ok(adapter.assertions > 0);
assert.match(await evaluate('(with-open-stream (s (funcall (miriclj::read-var "clojure.core-test.portability/string-reader") "abc")) (list (read-char s) (read-char s) (read-char s) (read-char s nil :end)))'),
  /\(#\\a #\\b #\\c :END\)/i);
assert.equal(report.tests.find(t => t.name === 'empty').status, 'zero-assertions');
assert.equal(report.tests.find(t => t.name === 'foreign').registered, 0);
assert.deepEqual(new Set(report.problems.map(p => p.type)), new Set(['load-error', 'test-error', 'zero-assertions']));
const mounted = new Set();
process.on('message', async ({file, dependencies, definitions, hostClassAssertions, referenceSites}) => {
  try {
    for (const path of [...dependencies, file]) {
      if (!mounted.has(path)) {
        session.vm.mountFile('/' + path, asyncSources?.[path] ?? await fs.readFile(new URL(path, upstream)));
        mounted.add(path);
      }
    }
    const deps = dependencies.map(path => quote('/' + path)).join(' ');
    const names = definitions.map(quote).join(' ');
    const selection = referenceSites ? " '(" + referenceSites.map(({line, column, feature}) =>
      `((${line} ${column}) ${quote(feature.slice(1))})`).join(' ') + ')' : '';
    const result = await evaluate(`(miriclj::run-suite ${quote('/' + file)} :${mode} '(${deps}) '(${names}) ${classSites(file, hostClassAssertions)}${selection})`);
    if (!result.endsWith(':SUITE-COMPLETED')) throw new Error('Incomplete guest response ' + result.slice(-600));
    process.send({done: true});
  } catch (error) {
    process.send({error: error.message, backtrace: error.backtrace?.slice(0, 2000)});
  }
});
// These dialect definitions were exercised by the fixture and stream check above.
process.send({ready: true, portabilityDefinitions: ['when-var-exists', 'big-int?', 'lazy-seq?', 't/assert-expr',
  'string-encoding', 'sleep', 'temp-filename', 'delete-file', 'with-temp-file', 'string-reader']});
