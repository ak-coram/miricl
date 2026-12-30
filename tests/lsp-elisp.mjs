import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {loadMiricl} from '../scripts/miricl-loader.mjs';
import {applyIndentation, withProjectFiles, withSession} from './lsp-session.mjs';
import {body, entry, files} from './lsp/js-definition.mjs';
import {examples} from '../repl/miriel/examples.mjs';

const directory = process.argv[2] ?? 'build/miriel/site';
const image = directory + '/miriel.wasm', library = directory + '/miriel-lsp.wasm';
const args = [loadMiricl, readFileSync(image), readFileSync(library),
  readFileSync(new URL('../repl/connect.lisp', import.meta.url), 'utf8')];
const fixtures = readFileSync(new URL('lsp/elisp.el', import.meta.url), 'utf8')
  .replaceAll('\r\n', '\n').split(/^;;; ([a-z-]+)\n/gmu);
const input = Object.fromEntries(fixtures.flatMap((name, i) => i % 2 ? [[name, fixtures[i + 1]]] : []));
const uri = 'file:///input.el', other = 'file:///helpers.el';
const textDocument = {uri};
const at = (line, character) => ({line, character});
const errors = items => items.filter(item => item.severity === 1).map(item => item.range.start.line);
const options = {tabSize: 2, insertSpaces: true};

await withSession(...args, 'utf-16', false, async ({open, change, close, pull, request, vm}) => {
  let version = 1;
  const replace = text => change(uri, text, ++version);
  const ask = (method, line, character, extra) => request('textDocument/' + method,
    {textDocument, position: at(line, character), ...extra});
  open(other, input.definitions);
  open(uri, input.caller);
  assert.deepEqual(await pull(other), []);
  const diagnostics = await pull(uri);
  assert.deepEqual(errors(diagnostics), [3, 4, 5]);
  assert(diagnostics.every(({code, source}) => code === 'invalid-arity' && source === 'miriel'));
  assert.equal((await ask('definition', 2, 9))[0].uri, uri);
  const [site] = await ask('definition', 2, 18);
  assert.equal(site.uri, other);
  assert.equal(site.range.start.line, 1);
  assert.match((await ask('hover', 2, 18)).contents.value, /Combine two numbers/u);
  const signature = await ask('signatureHelp', 3, 10);
  assert.equal(signature.signatures[0].label, '(Sample x &optional y)');
  assert.equal(signature.activeParameter, 1);
  assert((await ask('completion', 2, 20)).items.some(item => item.label === 'Sample' && item.detail.includes('optional')));
  const uses = await ask('references', 2, 18, {context: {includeDeclaration: false}});
  assert.deepEqual(uses.map(item => item.range.start.line), [2, 3]);
  assert((await request('workspace/symbol', {query: 'Sam'})).some(item => item.name === 'Sample'));
  assert((await request('textDocument/documentSymbol', {textDocument: {uri: other}}))
    .some(item => item.name === 'sample'));
  replace(input.problems);
  const warnings = await pull(uri);
  for (const code of ['unused-variable', 'free-variable', 'unknown-function'])
    assert(warnings.some(item => item.code === code && item.severity === 2), code);
  const dialect = input.problems.indexOf(': t') + 2;
  change(uri, 'nil', ++version, {start: at(0, dialect), end: at(0, dialect + 1)});
  assert(!(await pull(uri)).some(item => ['unused-variable', 'free-variable'].includes(item.code)));
  replace(input.malformed);
  assert((await pull(uri)).some(item => item.code === 'syntax'));
  replace(input.valid);
  assert.deepEqual(await pull(uri), []);
  replace(input.preprocessor);
  assert.deepEqual(await pull(uri), []);
  replace(input.macro);
  const macro = await pull(uri);
  assert.deepEqual(macro.map(x => [x.code, x.range.start.line]), [['invalid-arity', 4], ['invalid-arity', 6]]);
  assert.equal((await ask('signatureHelp', 3, 18)).activeParameter, 1);
  replace(input.classes);
  assert.deepEqual(errors(await pull(uri)), [10]);
  const member = (method, line, name) => ask(method, line, input.classes.split('\n')[line].lastIndexOf(name) + 1);
  assert.deepEqual((await member('definition', 9, 'tally')).map(site => site.range.start.line), [5, 6, 7]);
  assert.match((await member('hover', 9, 'tally')).contents.value, /Count items/u);
  for (const [line, name, target] of [
    [4, 'bin', 2], [6, 'bin-count', 3], [7, 'basket', 4], [7, 'count', 3],
    [7, 'box', 7], [8, 'basket', 4], [9, 'basket-p', 4],
  ]) assert.equal((await member('definition', line, name))[0].range.start.line, target);
  assert((await member('completion', 9, 'tally')).items.some(x => x.detail === '(tally box)'));
  replace(input.structures);
  const structure = (method, line, name) => ask(method, line, input.structures.split('\n')[line].lastIndexOf(name) + 1);
  for (const [line, name, target] of [
    [3, 'point', 2], [7, 'pin-at', 4], [8, 'at-x', 2], [8, 'at-label', 6], [8, 'marker-p', 5],
    [8, 'pin', 3], [9, 'make-point', 2], [9, 'copy-point', 2], [11, 'point-p', 2], [17, 'whole', 16],
  ]) assert.equal((await structure('definition', line, name))[0].range.start.line, target);
  const structs = await pull(uri);
  assert.deepEqual(errors(structs), [10, 11]);
  for (const line of [12, 13, 15])
    assert(structs.some(x => x.code === 'unknown-function' && x.range.start.line === line));
  replace(input.shadow);
  assert.equal((await ask('definition', 2, 15))[0].range.start.line, 1);
  assert.equal((await ask('definition', 3, 10))[0].range.start.line, 2);
  assert.deepEqual((await ask('documentHighlight', 3, 10)).map(x => x.range.start.line), [2, 3]);
  replace(input.complete);
  assert((await ask('completion', 1, 11)).items.some(x => x.label === 'local-value'));
  replace(input.instring);
  assert.equal(await ask('completion', 0, 9), null);
  replace(input.primitive);
  assert.match((await ask('hover', 0, 3)).contents.value, /Return OBJECT unchanged/u);
  replace(input.indent);
  assert.equal(applyIndentation(input.indent, await ask('formatting', 0, 0, {options})), input.aligned);
  const [selection] = await ask('selectionRange', 0, 7, {positions: [at(0, 7)]});
  assert.equal(selection.range.start.character, 7);
  assert(selection.parent);
  assert((await ask('foldingRange')).some(entry => entry.startLine === 0 && entry.endLine === 6));
  replace(input.inert);
  await pull(uri);
  assert.equal((await vm.evaluateAsync('(not (find-symbol "should-stay-uninterned" :miriel-symbols))')).output.trim(), 'T');
  // Live definitions should not require an open editor.
  await vm.evaluateElisp(input.live, {mode: 'hir'});
  replace(input['live-caller']);
  const live = (await ask('completion', 0, 6)).items.find(item => item.label === 'from-session');
  assert.match(live.documentation, /Keep N/u);
  assert((await pull(uri)).some(x => x.code === 'invalid-arity'));
  assert.match((await ask('hover', 0, 4)).contents.value, /Keep N/u);
  replace(input['live-variable']);
  assert.deepEqual(await pull(uri), []);
  for (const example of examples) {
    replace(readFileSync(new URL('../repl/miriel/' + example.file, import.meta.url), 'utf8'));
    const diagnostics = await pull(uri);
    assert.deepEqual(diagnostics.filter(x => x.severity === 1).map(x => x.code),
      example.id === 'arity' ? ['invalid-arity'] : [], example.file);
    if (example.id === 'loop') assert.deepEqual(diagnostics, []);
    if (example.id === 'symbols') {
      assert.equal((await ask('definition', 10, 9))[0].range.start.line, 4);
      assert.equal((await ask('definition', 12, 8))[0].range.start.line, 2);
    }
  }
  close(uri); close(other);
});

await withSession(...args, 'utf-32', true, async ({open, receive, change, close}) => {
  open(uri, input.malformed);
  assert((await receive()).params.diagnostics.some(x => x.code === 'syntax'));
  change(uri, input.valid, 2);
  const fixed = await receive();
  assert.equal(fixed.params.version, 2);
  assert.deepEqual(fixed.params.diagnostics, []);
  change(uri, input.project, 3);
  assert((await receive()).params.diagnostics.some(x => x.code === 'unknown-function'));
  open(other, input.unsaved);
  assert.equal((await receive()).params.uri, other);
  const caller = (await receive()).params;
  assert.equal(caller.uri, uri);
  assert.deepEqual(errors(caller.diagnostics), [1]);
  change(other, input.provider, 2);
  assert.equal((await receive()).params.uri, other);
  assert.deepEqual((await receive()).params.diagnostics, []);
  close(other);
  assert.equal((await receive()).params.uri, other);
  assert((await receive()).params.diagnostics.some(x => x.code === 'unknown-function'));
  close(uri);
  assert.deepEqual((await receive()).params.diagnostics, []);
});

await withProjectFiles(image, library, ['.el'], {...files, 'helpers.el': input.provider},
  async ({open, close, change, pull, request}, url, write, width) => {
    const caller = url('caller.el'), provider = url('helpers.el');
    open(caller, input.project);
    assert.deepEqual(await pull(caller), []);
    const [target] = await request('textDocument/definition',
      {textDocument: {uri: caller}, position: at(1, width('(list "🦊" (me'))});
    assert.equal(target.uri, provider);
    open(provider, input.unsaved);
    assert.deepEqual(errors(await pull(caller)), [1]);
    close(provider);
    assert.deepEqual(await pull(caller), []);
    change(caller, input.explicit, 2);
    assert.deepEqual(await pull(caller), []);
    await write('helpers.el', input.unsaved);
    assert.deepEqual(errors(await pull(caller)), [1]);

    change(caller, input.modules, 3);
    const definition = async (line, word) => {
      const position = at(line, input.modules.split('\n')[line].indexOf(word) + 1);
      return (await request('textDocument/definition', {textDocument: {uri: caller}, position}))?.[0];
    };
    assert.equal((await definition(0, 'widget')).uri, url(entry));
    const member = at(1, width(body.split('\r\n')[1].split('render')[0]));
    for (const line of [1, 2]) {
      const target = await definition(line, 'render');
      assert.equal(target.uri, url(entry));
      assert.deepEqual(target.range.start, member);
    }
    assert.equal(await definition(3, 'render'), undefined);
    assert.equal(await definition(4, 'widget'), undefined);
    await write(entry, '// shifted\n' + body);
    assert.deepEqual((await definition(1, 'render')).range.start, at(0, 0));
  });
console.log('miriel LSP, lint, live definitions, editing and project source tests passed.');
