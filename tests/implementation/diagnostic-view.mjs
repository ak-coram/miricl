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

let written = '', evaluated, invoked;
const terminal = new TerminalDebugger({write: text => {written += text;}});
const stop = {
  sessionId: 3, stopId: 4, threadId: 1, level: 1, threadName: 'user\u001b',
  diagnostic: {...diagnostic, frames: [...diagnostic.frames, {id: 9, name: 'caller'}, {id: 11, name: 'oldest'}]},
  restarts: [{id: 0, name: 'use', description: 'restart\u001b'},
    {id: 1, name: 'CL-USER::USE-TOTAL', description: 'replacement'}],
  frames: [{...diagnostic.frames[1], inspectable: true, form: 'total'},
    {id: 8, name: 'helper', inspectable: false},
    {id: 9, name: 'caller', inspectable: true, form: 'invoice'},
    {id: 11, name: 'oldest', inspectable: true, form: 'checkout'}],
  evaluate: (id, expression) => {evaluated = {id, expression};},
  invokeRestart: (id, options) => {invoked = {id, options};},
};
terminal.handle({type: 'stopped', stop});
assert.equal(terminal.prompt(), '7] ');
await terminal.command('bt');
assert.match(written, /2: adapter/u);
assert.doesNotMatch(written, /\u001b/u);
await terminal.command('frame 2');
assert.match(written, /inspectable/u);
assert.equal(terminal.prompt(), '7] ');
await terminal.command(':d');
assert.equal(terminal.prompt(), '9] ');
written = '';
await terminal.command('ba 1');
assert.match(written, /9: caller/u);
assert.doesNotMatch(written, /invoice|oldest/u);
await terminal.command('B');
assert.equal(terminal.prompt(), '11] ');
await terminal.command('CL-USER:up');
assert.equal(terminal.prompt(), '9] ');
terminal.handle({type: 'stopped', stop: {...stop, sessionId: 5, stopId: 6, parentSessionId: 3, level: 2}});
assert.equal(terminal.prompt(), '7[2] ');
terminal.handle({type: 'closed', sessionId: 5, parentSessionId: 3});
assert.equal(terminal.prompt(), '9] ');
await terminal.command('F');
assert.match(terminal.prompt(), /frame/iu);
await terminal.command('7');
assert.equal(terminal.prompt(), '7] ');
written = '';
await terminal.command('P');
assert.match(written, /7: invoice/u);
written = '';
await terminal.command('so');
assert.match(written, /total/u);
assert.match(written, /cost\.clj:4:4/u);
written = '';
await terminal.command('E');
assert.match(written, /Unknown name/u);
assert.match(written, /USE-TOTAL/u);
await terminal.command('eval total');
assert.deepEqual(evaluated, {id: 7, expression: 'total'});
written = '';
terminal.handle({type: 'stopped', stop: {...stop, stopId: 7, result: {output: 'output\n', values: ['value']}}});
assert.match(written, /output\nvalue/u);
await terminal.command('restart');
assert.match(written, /USE-TOTAL/u);
await terminal.command('us');
assert.match(written, /ambiguous/iu);
assert.equal(invoked, undefined);
assert.ok(terminal.ready);
await terminal.command('restart Use-T');
assert.deepEqual(invoked, {id: 1, options: {argumentsSource: '', frameId: 7}});
terminal.handle({type: 'closed', sessionId: 3});
assert.equal(terminal.active, undefined);

for (const [command, mode] of [['S', 'into'], ['N', 'over'], ['O', 'out'], ['stop', 'resume']]) {
  let action;
  terminal.handle({type: 'stopped', stop: {...stop, canStep: true,
    step: value => {action = value;}, resume: () => {action = 'resume';}}});
  await terminal.command(command);
  assert.equal(action, mode);
  terminal.handle({type: 'closed', sessionId: stop.sessionId});
}

// Exercise the real frame reader, captured output, restart argument
// evaluation in the caller, and the CONTINUE restart supplied by BREAK.
const runTerminal = async (input, ...options) => {
  const cli = spawnSync(process.execPath, [fileURLToPath(new URL('../../scripts/repl.mjs', import.meta.url)),
    process.argv[2] ?? 'miricl.wasm', ...options], {
    input: await readFile(new URL(input, import.meta.url)), encoding: 'utf8', timeout: 60000,
  });
  if (cli.error) throw cli.error;
  assert.equal(cli.status, 0, cli.stderr);
  return cli;
};
const debug = await runTerminal('../fixtures/terminal-debug.lisp');
assert.match(debug.stdout, /SKU = :CABLE/u);
assert.match(debug.stdout, /QUANTITY = 7/u);
assert.equal(debug.stdout.match(/Error: invalid frame input/gu)?.length, 1, 'Report a failed evaluation once.');
assert.match(debug.stdout, /checked caller\n7\n8\n/u);
assert.match(debug.stdout, /ambiguous/iu);
assert.match(debug.stdout, /^42$/mu);
assert.match(debug.stdout, /^99$/mu);
assert.match(debug.stdout, /^100$/mu);
assert.doesNotMatch(debug.stdout, /^101$/mu);
assert.match(debug.stdout, /^102$/mu);

// A warning burst can fill the report history between a stop and the
// corresponding abort. The debugger already displayed this occurrence.
const cli = await runTerminal('terminal-diagnostics.lisp', '--full-trace');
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
