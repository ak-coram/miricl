import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';

// Each edit addresses the original text. Applying from the end also lets
// us check for overlaps independently of the order the server chooses.
function applyIndentation(text, edits, spaces = true) {
  const lines = text.split('\n');
  let next;
  for (const {range: {start, end}, newText} of (edits ?? []).toSorted((a, b) =>
    b.range.start.line - a.range.start.line || b.range.start.character - a.range.start.character)) {
    const line = lines[start.line];
    assert.equal(start.line, end.line);
    assert(start.character >= 0 && start.character <= end.character);
    assert(end.character <= /^[ \t]*/u.exec(line)[0].length, line);
    if (next?.line === start.line) assert(end.character <= next.character, line);
    assert.match(newText, spaces ? /^ *$/u : /^[\t ]*$/u);
    lines[start.line] = line.slice(0, start.character) + newText + line.slice(end.character);
    next = start;
  }
  return lines.join('\n');
}

export default async function indent({open, change, close, request, capabilities, vm}) {
  assert(capabilities.documentFormattingProvider);
  assert.equal(capabilities.documentRangeFormattingProvider?.rangesSupport, true);
  const triggers = capabilities.documentOnTypeFormattingProvider;
  assert([triggers.firstTriggerCharacter, ...(triggers.moreTriggerCharacter ?? [])].includes('\n'));

  const uri = 'file:///cl-indent.lisp', options = {tabSize: 2, insertSpaces: true};
  const format = (method, params) => request('textDocument/' + method, {textDocument: {uri}, options, ...params});
  const [, forms, macros, literals, installed, invocation] =
    readFileSync(new URL('./lsp/cl-indent.lisp', import.meta.url), 'utf8').split(/^;;; [a-z]+\r?\n/mu);
  const expected = forms + macros + literals, lines = expected.split('\n');
  // Exercise both insertions and deletions. Leave multiline strings and
  // block comments untouched, including their internal whitespace.
  const source = (forms + macros).replace(/^ +/gmu, spaces => spaces.length === 2 ? '     ' : '') + literals;
  const at = line => ({line, character: 0});
  let version = 1;
  open(uri, source);
  await assert.rejects(format('rangeFormatting', {range: {start: at(2), end: at(1)}}), /-32602/u);
  await assert.rejects(format('formatting', {options: {...options, tabSize: 0}}), /-32602/u);
  for (const selected of [[2], [1, 4]]) {
    const ranges = selected.map(line => ({start: at(line), end: at(line + 1)}));
    const edits = selected.length === 1 ? await format('rangeFormatting', {range: ranges[0]})
      : await format('rangesFormatting', {ranges});
    const wanted = source.split('\n');
    for (const line of selected) wanted[line] = lines[line];
    assert.equal(applyIndentation(source, edits), wanted.join('\n'));
  }
  const ranges = [{start: at(2), end: at(3)}, {start: at(0), end: at(3)}];
  assert.deepEqual(await format('rangesFormatting', {ranges}), await format('rangeFormatting', {range: ranges[1]}));
  assert.equal(applyIndentation(source, await format('formatting')), expected);
  change(uri, expected, ++version);
  assert.deepEqual(await format('formatting') ?? [], []);

  // Type a newline after the first binding or the complete binding list.
  // The closing parenthesis of the surrounding LET or LET* is still absent.
  async function newline(prefix, spaces) {
    const text = prefix + '\n';
    change(uri, text, ++version);
    const edits = await format('onTypeFormatting', {position: at(prefix.split('\n').length), ch: '\n'});
    assert.equal(applyIndentation(text, edits), text + spaces);
  }
  for (const line of [1, 2, 4, 5])
    await newline(lines.slice(0, line).join('\n'), /^ */u.exec(lines[line])[0]);
  await newline(literals.split('\n')[0], '');

  const call = invocation.replace(/^ +/gmu, '').replaceAll('\n', '\r\n');
  change(uri, call, ++version);
  // The same document goes from ordinary call alignment to body indentation
  // as soon as the user installs a macro in the running image.
  const aligned = invocation.replace(/^  /gmu, ' '.repeat(call.indexOf(' ') + 1));
  assert.equal(applyIndentation(call, await format('formatting')), aligned.replaceAll('\n', '\r\n'));
  await vm.evaluateAsync(installed, {eof: true});
  assert.equal(applyIndentation(call, await format('formatting')), invocation.replaceAll('\n', '\r\n'));
  const tabs = await format('formatting', {options: {...options, insertSpaces: false}});
  assert.equal(applyIndentation(call, tabs, false), invocation.replace(/^  /gmu, '\t').replaceAll('\n', '\r\n'));
  close(uri);
}
