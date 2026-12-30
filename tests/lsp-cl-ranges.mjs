import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {isDeepStrictEqual} from 'node:util';
import {loadMiricl} from '../scripts/miricl-loader.mjs';
import {withSession} from './lsp-session.mjs';

const [image, library] = process.argv.slice(2);
const read = file => readFileSync(new URL(file, import.meta.url), 'utf8');
const args = [loadMiricl, readFileSync(image), readFileSync(library), read('../repl/connect.lisp')];
const source = read('./lsp/cl-ranges.lisp').replace(/\r?\n/gu, '\r\n');
const uri = 'file:///ranges.lisp', textDocument = {uri};
const before = (a, b) => a.line < b.line || (a.line === b.line && a.character <= b.character);

function checkChain(selection, ...expected) {
  const ranges = [];
  for (let item = selection; item; item = item.parent) {
    const {range, parent} = item;
    if (parent) {
      assert(before(parent.range.start, range.start) && before(range.end, parent.range.end));
      assert.notDeepEqual(range, parent.range);
    }
    ranges.push(range);
  }
  assert.deepEqual(ranges[0], expected[0]);
  for (const range of expected)
    assert(ranges.some(r => isDeepStrictEqual(r, range)), JSON.stringify({range, ranges}));
}

for (const encoding of ['utf-8', 'utf-16', 'utf-32']) {
  const width = text => encoding === 'utf-8' ? Buffer.byteLength(text)
    : encoding === 'utf-16' ? text.length : [...text].length;
  const lines = source.split('\r\n');
  function at(offset) {
    const parts = source.slice(0, offset).split('\r\n');
    return {line: parts.length - 1, character: width(parts.at(-1))};
  }
  function extent(first, last = first) {
    const a = source.indexOf(first), b = source.indexOf(last, a);
    assert(a >= 0 && b >= a, first);
    return {start: at(a), end: at(b + last.length)};
  }
  const all = {start: at(0), end: at(source.length)};
  const call = extent('(list', '#\\))'), quoted = extent("'#(", 'raw 🙂")');
  const vector = extent('#(', 'raw 🙂")'), atom = extent('|β)🙂;|');
  const literal = extent('" ; )', 'raw 🙂"'), comment = extent('#| outer', '🙂 |#');
  const feature = extent('#+(and)', 'α🙂)'), discarded = extent('#-(and)', 'body)');
  const tail = extent('(unfinished', 'tail🙂');
  const positions = [extent('α🙂').start, extent('β').start, extent('inner').start,
    extent('raw').start, extent('body').start, extent('tail').start, extent('β').start];
  await withSession(...args, encoding, false, async ({open, change, close, request, capabilities, send, receive}) => {
    assert(capabilities.foldingRangeProvider && capabilities.selectionRangeProvider);
    const fold = () => request('textDocument/foldingRange', {textDocument});
    const select = positions => request('textDocument/selectionRange', {textDocument, positions});
    open(uri, source);
    const selections = await select(positions);
    assert.equal(selections.length, positions.length);
    checkChain(selections[0], extent('α🙂'), extent('(chosen', 'α🙂)'), feature, call, all);
    checkChain(selections[1], atom, vector, quoted, call, all);
    checkChain(selections[2], comment, call, all);
    checkChain(selections[3], literal, vector, quoted, call, all);
    checkChain(selections[4], discarded, call, all);
    checkChain(selections[5], extent('tail🙂'), {...tail, end: all.end}, all);
    assert.deepEqual(selections[6], selections[1]);
    assert.deepEqual(await select([]), []);
    for (const bad of [undefined, null, {}, [null], [at(0), {}],
      [{line: 1.5, character: 0}], [{line: 1, character: -1}]])
      await assert.rejects(select(bad), /-32602/u);
    if (encoding !== 'utf-32') {
      const {line, character} = extent('🙂').start;
      await assert.rejects(select([{line, character: character + 1}]), /-32602/u);
    }
    assert.deepEqual(await select(positions), selections);

    const folds = await fold();
    for (const {startLine, endLine} of folds)
      assert(startLine >= 0 && startLine < endLine && endLine < lines.length);
    function checkFold({start, end}, kind) {
      const item = folds.find(f => f.startLine === start.line && f.endLine === end.line);
      assert(item, JSON.stringify({start, end, folds}));
      if (kind) assert.equal(item.kind, kind);
      assert.equal(item.startCharacter, width(lines[start.line]));
      assert.equal(item.endCharacter, end.character);
    }
    checkFold(extent(';; notes', 'next 🙂'), 'comment');
    checkFold(comment, 'comment');
    checkFold(discarded, 'comment');
    for (const range of [call, vector, literal, feature, tail]) checkFold(range);
    for (const method of ['textDocument/selectionRange', 'textDocument/foldingRange']) {
      send(method, {textDocument, positions}, 'stop');
      send('$/cancelRequest', {id: 'stop'});
      assert.equal((await receive()).error?.code, -32800);
    }

    // Both queries follow the shifted source, including reused scanner regions.
    change(uri, ';' + 'x'.repeat(2500) + '\n' + source, 2);
    await fold();
    change(uri, '\n', 3, {start: at(0), end: at(0)});
    const shift = point => ({...point, line: point.line + 2});
    assert.deepEqual((await select([shift(positions[1])]))[0].range,
      {start: shift(atom.start), end: shift(atom.end)});
    assert((await fold()).some(f => f.startLine === shift(comment.start).line && f.kind === 'comment'));
    change(uri, '', 4);
    assert.deepEqual(await fold(), []);
    checkChain((await select([at(0)]))[0], {start: at(0), end: at(0)});
    close(uri);
    await assert.rejects(fold(), /-32801/u);
    await assert.rejects(select(positions), /-32801/u);
  });
}

for (const rangeLimit of [0, 2]) {
  const foldingRange = {lineFoldingOnly: true, rangeLimit};
  await withSession(...args, 'utf-16', false, async ({open, request}) => {
    open(uri, source);
    const folds = await request('textDocument/foldingRange', {textDocument});
    assert.equal(folds.length, rangeLimit);
    if (rangeLimit) {
      const lines = source.split('\r\n');
      const call = lines.findIndex(line => line.startsWith('(list'));
      const sibling = lines.findIndex(line => line.includes('(separate)'));
      assert.equal(folds.find(item => item.startLine === call)?.endLine, sibling - 1);
    }
    for (const item of folds) {
      assert(item.startLine < item.endLine);
      assert(!('startCharacter' in item || 'endCharacter' in item));
    }
  }, {capabilities: {textDocument: {diagnostic: {}, foldingRange}}});
}
console.log('Common Lisp selection and folding passed.');
