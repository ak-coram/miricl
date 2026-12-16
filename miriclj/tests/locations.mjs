import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {restoredMarkers} from '../../tests/implementation/restored-text.mjs';

export const definitions = await readFile(new URL('locations.clj', import.meta.url), 'utf8');
const spelling = message => message === 'Generated' ? '(emit-throw)' : '(throw (ex-info "' + message + '" {}))';
const retained = ['Inspected', 'Local', 'Generated', 'Inherited', 'Enabled'];

export function checkRetainedText(vm) {
  const expected = retained.map(spelling);
  const markers = [...expected, ...['Ordinary', 'Listed', 'Cleared', 'Disabled'].map(spelling), '-source-marker'];
  assert.deepEqual(restoredMarkers(vm, markers), new Set(expected));
}

export async function checkLocations(evaluate, mode, owner, file, revision) {
  const original = definitions.replaceAll('saved.locations', owner);
  for (const [name, prefix] of [['discard-input', '(defmacro discard-input'], ['label', '(def label'],
    ['multi', '(defn multi'], ['ordinary', '(defn ordinary'], ['cleared', '(defn ^{:miriclj/debug false} cleared']]) {
    const start = original.indexOf(prefix);
    assert.ok(start >= 0);
    const lines = original.slice(0, start).split('\n');
    const expected = [JSON.stringify(file), lines.length, [...lines.at(-1)].length + 1,
      [...original.slice(0, start)].length, JSON.stringify(revision) ?? 'nil'];
    const query = "((juxt :file :line :column :miriclj/start :miriclj/revision) (meta #'" + owner + '/' + name + '))';
    assert.equal((await evaluate(query, {mode})).value, '[' + expected.join(' ') + ']', name);
  }
  const end = original.indexOf('\n', original.indexOf('(defn multi'));
  assert.equal((await evaluate("((juxt :doc :arglists :miriclj/end) (meta #'" + owner + '/multi))', {mode})).value,
    '["Pick the first value." ([x] [x y]) ' + [...original.slice(0, end)].length + ']');
  assert.equal((await evaluate('(' + owner + '/redacted)', {mode})).value, '42');
  for (const [name, message, args = ''] of [['ordinary', 'Ordinary'], ['inspected', 'Inspected'], ['listed', 'Listed'],
    ['local', 'Local'], ['emitted', 'Generated'], ['inherited', 'Inherited'], ['cleared', 'Cleared'],
    ['mixed', 'Enabled', ' true'], ['mixed', 'Disabled', ' false']]) {
    const call = owner + '/' + name;
    const source = '[(' + call + args + ')]';
    const failure = await evaluate(source, {mode, file: 'later.clj', revision: 'later'})
      .then(() => assert.fail('Expected a throw in ' + call), error => error);
    const record = failure.diagnostic;
    assert.equal(record?.language, 'clojure', failure.message);
    assert.equal(record.message, message);
    assert.equal(record.phase, 'execution');
    assert.doesNotMatch(JSON.stringify(record), /-source-marker/u);
    const caller = record.frames.find(frame => frame.site?.source === 'later.clj');
    assert.ok(caller, 'Missing the live invocation of ' + call);
    assert.equal(source.slice(caller.site.start, caller.site.end), '(' + call + args + ')');
    const marked = retained.includes(message);
    assert.equal(record.primary.source, file, call);
    assert.equal(record.primary.revision, revision);
    assert.equal(record.primary.name, call);
    assert.equal([...original].slice(record.primary.start, record.primary.end).join(''), spelling(message));
    assert.equal(record.primary.excerpt, marked ? spelling(message) : undefined);
    if (message === 'Generated') assert.ok(record.expansion.some(step => step.operator === 'emit-throw'));
    if (marked) assert.equal(record.primary.excerptStart, record.primary.start);
    else assert.ok(record.frames.filter(frame => frame.site?.source === file)
      .every(frame => frame.site.excerpt === undefined));
  }
  assert.equal((await evaluate('(inc 41)', {mode})).value, '42');
}

export async function checkOmitted(evaluate, mode, owner, file) {
  const sources = ['hidden', 'listed', 'inspected'].map(name => "(:file (meta #'" + owner + '/' + name + '))');
  assert.equal((await evaluate('[' + sources.join(' ') + ']', {mode})).value, '[nil "' + file + '" "' + file + '"]');
  const source = '[(' + owner + '/hidden "quiet")]';
  await assert.rejects(evaluate(source, {mode, file: 'later.clj'}), error => {
    const record = error.diagnostic;
    assert.equal(record?.message, 'quiet');
    assert.equal(record.primary.source, 'later.clj');
    assert.equal(source.slice(record.primary.start, record.primary.end), source.slice(1, -1));
    assert.ok(record.frames.every(frame => frame.site?.source !== file));
    return true;
  });
}
