import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {namespaceInventory, referenceProjection} from './suite-inventory.mjs';
import {account, primaryReferenceProblems} from './suite-report.mjs';

// An unrelated type error can occupy exactly the same assertion or interrupt
// the same prefix of the ordinary with-open run as the missing close method.
const file = 'clojure/core_test/with_open.cljc', name = 'test-with-open';
const before = {line: 28, column: 7, name}, after = {line: 49, column: 9, name};
const entry = {file, assertionSites: [before, after]};
const passed = site => ['pass', site.line, site.column, site.name, '/' + file];
const cleanup = {type: 'test-error', category: 'TYPE', detail: 'Resource has no close method'};
const issue = {...before, type: 'assertion-error', category: cleanup.category, detail: cleanup.detail};
const prefix = [['assertion-error', before.line, before.column, name, '/' + file, issue.detail, issue.category]];
function check(problems, diagnostics, events = prefix) {
  return primaryReferenceProblems(entry, events, {loaded: true, problems, diagnostics});
}
assert.deepEqual(check([cleanup], [issue]), []);
assert.ok(check([{...cleanup, detail: 'Expected a number'}], [issue]).some(p => p.type === 'unexpected-primary-execution'));
assert.ok(check([cleanup], [{...issue, detail: 'Expected a number'}]).some(p => p.type === 'unexpected-primary-diagnostic'));
assert.deepEqual(check([], [], [passed(before), passed(after)]), []);

const catchFile = 'clojure/core_test/ex_info.cljc';
const load = {type: 'load-error', category: 'COMPILE'};
function checkCatch(reason) {
  const problems = [{...load, detail: '/' + catchFile + ':60:18: ' + reason}];
  return primaryReferenceProblems({file: catchFile, assertionSites: []}, [], {loaded: false, problems, diagnostics: []});
}
assert.deepEqual(checkCatch('Expected an unqualified binding name'), []);
assert.ok(checkCatch('Unknown function').some(p => p.type === 'unexpected-primary-execution'));

// Each alternate is selected at exactly one site in the pinned source.
// The independent inventory must still require the other active assertions.
for (const [op, feature, nonThrowingLines] of [
  ['char', ':jank', [19]],
  ['plus', ':lpy', [94, 95]], ['minus', ':lpy', [115, 116]],
  ['star', ':lpy', [106, 107, 108, 109]], ['inc', ':phel', [32]], ['dec', ':phel', [30]],
]) {
  const file = 'clojure/core_test/' + op + '.cljc';
  const source = await fs.readFile(new URL('../upstream/test/' + file, import.meta.url), 'utf8');
  const entry = namespaceInventory(source, file, true);
  const {sites, inventory} = referenceProjection(source, file);
  assert.equal(sites.length, 1);
  assert.equal(sites[0].feature, feature);
  const selected = inventory.conditionals.filter((s, i) => s.selected !== entry.conditionals[i].selected);
  assert.deepEqual(selected.map(s => [s.line, s.column, s.selected]), [[sites[0].line, sites[0].column, feature]]);
  const rawEvents = entry.assertionSites.map(({line, column, name}) => nonThrowingLines.includes(line)
    ? ['failure', line, column, name, '/' + file, 'false'] : ['pass', line, column, name, '/' + file]);
  const diagnostics = rawEvents.filter(e => e[0] === 'failure').map(([type, line, column, name, file, detail]) =>
    ({type, line, column, name, file, detail}));
  assert.deepEqual(diagnostics.map(d => d.line), nonThrowingLines);
  const check = (events, diagnostics) => primaryReferenceProblems(entry, events, {loaded: true, problems: [], diagnostics});
  assert.deepEqual(check(rawEvents, diagnostics), []);
  const comparison = inventory.guards.filter(g => g.active).map(({line, column, name}) =>
    ['guard', line, column, name, 'clojure.core/' + name, 'supported']);
  comparison.push(['loaded']);
  for (const test of inventory.tests.filter(t => t.active)) {
    const loc = [test.line, test.column, test.name];
    comparison.push(['registered', ...loc], ['executed', ...loc]);
    for (const {line, column, name} of inventory.assertionSites.filter(s => s.name === test.name))
      comparison.push(['asserting', line, column, name, '/' + file], ['pass', line, column, name, '/' + file]);
    comparison.push(['completed', ...loc]);
  }
  assert.equal(account(inventory, comparison).status, 'passed');
  const first = comparison.find(e => e[0] === 'pass');
  const omitted = comparison.filter(e => !(['asserting', 'pass'].includes(e[0]) && e[1] === first[1] && e[2] === first[2]));
  assert.ok(account(inventory, omitted).problems.some(p => p.type === 'assertion-site-coverage'));
  assert.ok(check(rawEvents.slice(1), diagnostics).some(p => p.type === 'assertion-site-coverage'));
  assert.ok(check(rawEvents, diagnostics.slice(1)).some(p => p.type === 'missing-expected-failure'));
  const unrelated = {...diagnostics[0], type: 'assertion-error', category: 'TYPE', detail: 'Expected a number'};
  assert.ok(check(rawEvents, [unrelated, ...diagnostics.slice(1)]).some(p => p.type === 'unexpected-primary-diagnostic'));
  assert.ok(check(rawEvents, [{...diagnostics[0], line: 1}, ...diagnostics.slice(1)])
    .some(p => p.type === 'unexpected-primary-diagnostic'));
}
