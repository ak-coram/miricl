import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';
import {applyIndentation, withSession} from '../../tests/lsp-session.mjs';

const [image, library] = process.argv.slice(2);
const read = async file => (await fs.readFile(file, 'utf8')).replaceAll('\r\n', '\n');
const example = (await read('tests/lsp/destructure.clj')).trimEnd();
const [, forms, macros, readers, literals] = (await read('miriclj/tests/lsp-indent.clj'))
  .split(/^;;; [a-z]+\n/mu);
const at = (line, character = 0) => ({line, character});
const lines = (first, last = first) => ({start: at(first), end: at(last + 1)});
const options = {tabSize: 2, insertSpaces: true};

async function indent({open, change, close, request, capabilities}) {
  assert(capabilities.documentFormattingProvider);
  assert.equal(capabilities.documentRangeFormattingProvider?.rangesSupport, true);
  const triggers = capabilities.documentOnTypeFormattingProvider;
  assert([triggers.firstTriggerCharacter, ...(triggers.moreTriggerCharacter ?? [])].includes('\n'));

  const uri = 'file:///layout.cljc';
  const format = (method = 'formatting', extra) => request('textDocument/' + method,
    {textDocument: {uri}, options, ...extra});
  let version = 1;
  const set = (text, range) => change(uri, text, ++version, range);
  async function newline(prefix, target, suffix = '') {
    const text = prefix + '\n' + suffix;
    set(text);
    const edits = await format('onTypeFormatting', {position: at(prefix.split('\n').length), ch: '\n'});
    assert.equal(applyIndentation(text, edits), prefix + '\n' + target + suffix.trimStart());
  }

  // The call starts after a destructured key. The previous map entry
  // shares the same line, but its indentation does not apply to the call.
  const rows = example.split('\n'), last = rows.length - 1;
  const before = rows.slice(0, last).join('\n');
  const continuation = rows[last].trimStart();
  const source = before + '\n       ' + continuation;
  open(uri, source);
  const range = {start: at(last), end: at(last)};
  for (const edits of [await format(), await format('rangeFormatting', {range})])
    assert.equal(applyIndentation(source, edits), example);
  await newline(before, ' '.repeat(20));
  await newline(before, ' '.repeat(20), '       ' + continuation);
  const unindented = example.replace(/^ +/gmu, '');
  set(unindented);
  assert.equal(applyIndentation(unindented, await format()), example);

  // Ranges use the original coordinates and unselected lines keep their
  // original columns. Reversed requests fail without breaking the session.
  const specimen = rows.map((row, i) => i % 2 ? row.trimStart() : row).join('\n');
  set('(f\tx\ny)');
  await assert.rejects(format('formatting', {options: {...options, tabSize: 2147483647}}), /-32602/u);
  assert.equal(applyIndentation('(f\tx\ny)', await format()), '(f\tx\n    y)');
  set(specimen);
  await assert.rejects(format('rangeFormatting', {range: {start: at(2), end: at(1)}}), /-32602/u);
  await assert.rejects(format('formatting', {options: {...options, tabSize: 0}}), /-32602/u);
  await assert.rejects(format('formatting', {options: {...options, insertSpaces: 1}}), /-32602/u);
  const ranges = [lines(3), lines(1), lines(0, 1)];
  assert.equal(applyIndentation(specimen, await format('rangesFormatting', {ranges})), example);
  assert.equal(applyIndentation(specimen, await format('rangeFormatting', {range: lines(1)})),
    rows.map((row, i) => i === 3 ? row.trimStart() : row).join('\n'));
  assert.deepEqual(await format('onTypeFormatting', {position: at(1), ch: 'x'}) ?? [], []);

  // Check a correction across all enclosing forms, literal preservation,
  // and a second pass after the client applies the edits.
  const expected = forms + macros + readers + literals;
  const broken = (forms + macros + readers).replace(/^ +/gmu, s => s.length === 2 ? '     ' : '') + literals;
  set(broken);
  assert.equal(applyIndentation(broken, await format()), expected);
  set(expected);
  assert.deepEqual(await format() ?? [], []);
  const crlf = example.replaceAll('\n', '\r\n');
  const tabbed = crlf.replace(/^ +/gmu, '\t');
  set(tabbed);
  const preferences = {options: {tabSize: 4, insertSpaces: false}};
  assert.equal(applyIndentation(tabbed, await format('formatting', preferences)), crlf);
  set(crlf);
  assert.deepEqual(await format('formatting', preferences) ?? [], []);

  // A changed macro annotation must take effect even if none of its
  // callers changed. Leave an incomplete, nested macro body on screen.
  const prefix = macros.split('\n').slice(0, 3).join('\n');
  await newline(prefix, '  ');
  const column = prefix.indexOf('1');
  set('0', {start: at(0, column), end: at(0, column + 1)});
  const updated = prefix.replace('1', '0') + '\n';
  assert.equal(applyIndentation(updated, await format('onTypeFormatting', {position: at(3), ch: '\n'})),
    updated + ' '.repeat(prefix.split('\n').at(-1).indexOf('left')));
  await newline(literals.split('\n')[0], '');
  await newline(literals.split('\n').slice(0, 5).join('\n'), '');
  await newline(forms.split('\n').slice(0, 8).join('\n'), ' '.repeat(9));
  close(uri);
}

await withSession(loadMiricl, await fs.readFile(image), await fs.readFile(library),
  await read('repl/connect.lisp'), 'utf-16', false, indent);
console.log('Verified Clojure document, range and newline indentation.');
