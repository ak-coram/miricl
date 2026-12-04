import assert from 'node:assert/strict';
import {primaryReferenceProblems} from './suite-report.mjs';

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
