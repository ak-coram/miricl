// Presentation must preserve frame identities and worksheet privacy.
import assert from 'node:assert/strict';
import {spawnSync} from 'node:child_process';
import {readFile} from 'node:fs/promises';
import {fileURLToPath} from 'node:url';
import {diagnosticUI} from '../../scripts/repl-diagnostics.mjs';
import {TerminalDebugger} from '../../scripts/terminal-debugger.mjs';
import {DevRepl} from '../../scripts/dev-repl.mjs';

const site = {source: 'cost.clj', line: 4, column: 4, start: 13, end: 14,
  excerpt: '🙂\t中x', excerptStart: 10};
const diagnostic = {
  severity: 'error', language: 'clojure', kind: 'resolution', phase: 'compile-syntax-check',
  namespace: 'billing', message: 'Unknown name\u001b[0m\n\u202e', primary: site,
  expansion: [{operator: 'account', status: 'failed', input: 'private form'}],
  actual: 'private value', data: 'private data',
  causes: [{kind: 'reader', message: 'Cannot read', data: 'private cause'}],
  frames: [{id: 2, name: 'adapter', role: 'helper'}, {id: 7, name: 'invoice', role: 'user', site}],
};
const displayed = diagnosticUI.format(diagnostic, true);
assert.match(displayed, /compile-syntax-check.*billing/u);
assert.match(displayed, /\n4 \| 🙂  中x\n  \| {7}\^/u);
assert.match(diagnosticUI.format({...diagnostic, primary: {...site, excerpt: 'a\u0301\tx'}}), /\n  \| {3}\^/u);
assert.doesNotMatch(diagnosticUI.format({...diagnostic, primary: {...site, excerpt: '👍🏽 x'}}), /\^/u);
assert.match(displayed, /7: invoice\s+cost.clj:4:4/u);
assert.match(displayed, /private cause/u);
assert.doesNotMatch(displayed, /adapter|[\u001b\u202e]/u);
assert.doesNotMatch(diagnosticUI.format({...diagnostic, hideExcerpts: true}), /中/u);
const noValues = diagnosticUI.format({...diagnostic, hideValues: true}, 'all');
assert.match(noValues, /中x/u);
assert.doesNotMatch(noValues, /private/u);
const historical = diagnosticUI.text({...diagnostic, primary: {...site, revision: 1}},
  {editor: {lookup: () => undefined}});
assert.match(historical, /cost\.clj:4:4.*historical/u);
assert.match(historical, /中x/u, 'A saved debug excerpt can still explain an old location.');
for (const details of [false, true, 'all']) {
  const saved = diagnosticUI.text(diagnostic, {details, history: true});
  assert.match(saved, /cost.clj:4:4/u);
  assert.doesNotMatch(saved, /中|private/u);
}

// Two selections in an unchanged worksheet share one identity. Cross
// several UTF-16 checkpoints, including a supplementary character per pair.
const input = new EventTarget(), link = {replaceWith() {}};
const prefix = 'λ🙂'.repeat(600) + '\n\t';
Object.assign(input, {value: prefix + 'boom', selectionStart: prefix.length, focus() {},
  ownerDocument: {querySelectorAll: () => [link]},
  setSelectionRange(start, end) {this.selected = this.value.slice(start, end);}});
const editor = diagnosticUI.editor(input, []);
const whole = editor.begin(input.value);
const part = editor.begin('boom', true);
assert.deepEqual(part, {...whole, start: 1202, line: 2, column: 2});
const range = {...part, source: part.file, end: 1206};
assert.equal(editor.lookup({...range, end: 1207}), undefined);
editor.lookup(range).attach(link);
link.onclick(); assert.equal(input.selected, 'boom');
input.value = prefix + 'safe'; input.selected = undefined;
input.dispatchEvent(new Event('input'));
assert.notEqual(editor.begin(input.value).file, whole.file);
link.onclick(); assert.equal(input.selected, undefined);
assert.equal(editor.lookup(range), undefined);

let written = '', evaluated;
const terminal = new TerminalDebugger({write: text => {written += text;}});
terminal.handle({type: 'stopped', stop: {
  sessionId: 3, stopId: 4, threadId: 1, level: 1, threadName: 'user\u001b',
  diagnostic, restarts: [{id: 0, name: 'use', description: 'restart\u001b'}],
  frames: [{...diagnostic.frames[1], inspectable: true, form: 'total'}],
  evaluate: (id, expression) => {evaluated = {id, expression};},
}});
await terminal.command('bt');
assert.match(written, /2: adapter/u);
assert.doesNotMatch(written, /\u001b/u);
await terminal.command('frame 2');
assert.match(written, /inspectable/u);
await terminal.command('frame 7');
await terminal.command('eval total');
assert.deepEqual(evaluated, {id: 7, expression: 'total'});
terminal.handle({type: 'closed', sessionId: 3});
assert.equal(terminal.active, undefined);

// A warning burst can fill the report history between a stop and the
// corresponding abort. The debugger already displayed this occurrence.
const cli = spawnSync(process.execPath, [fileURLToPath(new URL('../../scripts/repl.mjs', import.meta.url)),
  process.argv[2] ?? 'miricl.wasm', '--full-trace'], {
  input: await readFile(new URL('terminal-diagnostics.lisp', import.meta.url)), encoding: 'utf8', timeout: 60000,
});
if (cli.error) throw cli.error;
assert.equal(cli.status, 0, cli.stderr);
assert.match(cli.stdout, /Warning: check order 47/u);
assert.match(cli.stdout, /^error \[.*\] +order failed/mu);
assert.doesNotMatch(cli.stderr, /^error \[.*\] +order failed/mu);
assert.match(cli.stdout, /^42$/mu);

// The development bridge is a line-oriented terminal, including when
// several commands and a partial-output failure share a single packet.
const original = globalThis.WebSocket, received = [], evaluatedLines = [];
try {
  globalThis.WebSocket = class {
    static OPEN = 1;
    readyState = 1;
    send(bytes) {received.push(new TextDecoder().decode(bytes));}
    close() {}
  };
  const bridge = new DevRepl({async evaluateAsync(source, context) {
    evaluatedLines.push([source, context.source, context.revision]);
    if (source === 'bad\n')
      throw Object.assign(new Error('problem'), {output: 'before\n', diagnostic: {text: 'short', id: 33}, backtrace: 'trace\u001b'});
    if (source === '(+ 40\n') return {output: '', incomplete: true};
    return {output: '42\n'};
  }});
  bridge.socket.onmessage({data: 'bad\n,details\n(+ 40\n2)\n,details\n'});
  await new Promise(resolve => setImmediate(resolve));
  bridge.close();
} finally {globalThis.WebSocket = original;}
assert.deepEqual(evaluatedLines, [['bad\n', '<dev-1>', 1], ['(+ 40\n', '<dev-2>', 2], ['(+ 40\n2)\n', '<dev-2>', 2]]);
assert.match(received.join(''), /^before\nshort\nmiricl> trace\\u001b\nmiricl> \.\.\.> 42\nmiricl> No previous error trace\./u);
console.log('Diagnostic views preserve frame IDs, terminal widths, bridge text and source-free Clojure reports.');
