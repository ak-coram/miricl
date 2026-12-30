import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {loadMiricl} from '../scripts/miricl-loader.mjs';
import {withSession} from './lsp-session.mjs';

const [image, library] = process.argv.slice(2);
const fixture = await fs.readFile(new URL('./lsp/clj-ranges.cljc', import.meta.url), 'utf8');
await withSession(loadMiricl, await fs.readFile(image), await fs.readFile(library),
  await fs.readFile('repl/connect.lisp', 'utf8'), 'utf-16', false, check);

async function check({open, change, request, close}) {
  const uri = 'file:///ranges.cljc';
  const query = (method, params) => request('textDocument/' + method, {textDocument: {uri}, ...params});
  const newline = '\r\n', origin = {line: 0, character: 0};
  // Move a previously scanned region by inserting a whole line before it.
  let text = ';' + 'x'.repeat(1200) + newline + fixture.replace(/\r?\n/gu, newline);
  open(uri, text);
  await verify();
  const prefix = ';; λ🟢' + newline;
  change(uri, prefix, 2, {start: origin, end: origin});
  text = prefix + text;
  await verify();
  // Interrupt a metadata map in an unfinished conditional, then complete
  // that same form with an edit at the end of the buffer.
  const cut = text.indexOf(':private') + ':private'.length;
  const partial = text.slice(0, cut).split(newline);
  const end = {line: partial.length - 1, character: partial.at(-1).length};
  change(uri, text.slice(0, cut), 3);
  const [caret] = await query('selectionRange', {positions: [end]});
  assert.deepEqual(caret.range.end, end);
  assert.equal(caret.range.start.character, partial.at(-1).indexOf(':private'));
  assert((await query('foldingRange')).some(item => item.endLine === end.line));
  change(uri, text.slice(cut), 4, {start: end, end});
  await verify();
  close(uri);

  async function verify() {
    const lines = text.split(newline);
    function at(token) {
      const line = lines.findIndex(s => s.includes(token));
      assert(line >= 0, token);
      return {line, character: lines[line].indexOf(token)};
    }
    const starts = [];
    let offset = 0;
    for (const line of lines) {
      starts.push(offset);
      offset += line.length + newline.length;
    }
    const index = p => starts[p.line] + p.character;
    const cases = [
      [':inactive', ':inactive', '["λ🟢"', '(def browser-only', '#?(:cljs'],
      [':private', ':private', '{:doc', '^{:doc', '(def ^', '#?(:cljs'],
      [':alternative', ':alternative', '[[:alternative', '#?@(', "'[#?@"],
      [':closed', ':closed', '#{:open', "'[#?@"],
      [':ignored', '#_(def discarded'],
    ];
    const positions = cases.map(([token]) => at(token));
    const selections = await query('selectionRange', {positions});
    for (const [i, [token, ...prefixes]] of cases.entries()) {
      const chain = [];
      for (let item = selections[i]; item; item = item.parent)
        chain.push(text.slice(index(item.range.start), index(item.range.end)));
      for (const prefix of prefixes)
        assert(chain.some(s => s.startsWith(prefix)), JSON.stringify({token, prefix, chain}));
    }
    const folds = await query('foldingRange');
    for (const token of ['#?(:cljs', '(def browser-only', '^{:doc', '#?@(', '#{:open', '#_(def discarded']) {
      const fold = folds.find(item => item.startLine === at(token).line);
      assert(fold?.endLine > fold?.startLine, token);
      assert.equal(fold.kind === 'comment', token.startsWith('#_'));
    }
    // Structural ranges include inactive syntax. Only active declarations
    // contribute to the symbol index for the very same snapshot.
    const names = (await query('documentSymbol')).map(item => item.name);
    assert(names.includes('selected') && names.includes('quoted'));
    assert(!names.includes('discarded') && !names.includes('browser-only'));
    const issues = (await query('diagnostic')).items.filter(item => item.code === 'invalid-arity');
    assert.deepEqual(issues.map(item => item.range.start.line), [at(':active-call').line]);
  }
}
