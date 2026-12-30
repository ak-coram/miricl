import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';

const [, provider, caller, replacement, spaces, forms, duplicate] =
  readFileSync(new URL('./lsp/cl-references.lisp', import.meta.url), 'utf8').split(/^;;; [a-z]+\r?\n/mu);

export default async function references({open, change, close, request, capabilities, pull}) {
  assert(capabilities.referencesProvider);
  assert(capabilities.documentHighlightProvider);
  assert(capabilities.workspaceSymbolProvider);
  const a = 'file:///xref-provider.lisp', b = 'file:///xref-caller.lisp', c = 'file:///xref-other.lisp';
  const width = text => capabilities.positionEncoding === 'utf-8' ? Buffer.byteLength(text)
    : capabilities.positionEncoding === 'utf-32' ? [...text].length : text.length;
  const source = new Map([[a, provider], [b, caller], [c, duplicate]]);
  function site(uri, line, index = 0, name = 'convert') {
    const text = source.get(uri).split('\n')[line];
    const start = [...text.matchAll(new RegExp(name, 'gu'))][index]?.index;
    assert.notEqual(start, undefined, name + ' in ' + text);
    const pos = n => ({line, character: width(text.slice(0, n))});
    return {uri, range: {start: pos(start), end: pos(start + name.length)}};
  }
  const cursor = ({uri, range: {start}}) => ({textDocument: {uri}, position: start});
  const refs = (where, includeDeclaration = true) => request('textDocument/references',
    {...cursor(where), context: {includeDeclaration}});
  const highlights = where => request('textDocument/documentHighlight', cursor(where));
  const definition = where => request('textDocument/definition', cursor(where));
  const symbols = () => request('workspace/symbol', {query: 'CONVert'});
  function check(actual, expected) {
    const byPosition = (a, b) => (a.uri ?? '').localeCompare(b.uri ?? '')
      || a.range.start.line - b.range.start.line || a.range.start.character - b.range.start.character;
    assert.deepEqual(actual.slice().sort(byPosition), expected.slice().sort(byPosition));
  }

  open(b, caller);
  const first = site(b, 3), fromAlias = {uri: b, range: {start: {...first.range.start,
    character: first.range.start.character - 'src:'.length}}};
  assert.deepEqual(await refs(fromAlias), []);
  open(a, provider);
  const declaration = site(a, 2), recursion = site(a, 2, 1);
  const calls = [first, site(b, 3, 1), site(b, 3, 2), site(b, 5, 1), site(b, 7, 3)];
  check(await refs(fromAlias), [declaration, recursion, ...calls]);
  check(await refs(declaration, false), [recursion, ...calls]);
  check(await highlights(first), calls.map(({range}) => ({range, kind: 2})));
  check(await definition(first), [declaration]);
  assert((await pull(b)).some(d => d.code === 'invalid-arity' && d.range.start.line === 3));
  assert((await symbols()).some(item => item.location.uri === a && item.location.range.start.line === 2));

  // Three different lexical contours for one spelling, plus a global
  // function call inside FLET's definition and a quoted global designator.
  check(await refs(site(b, 7)), [site(b, 5), site(b, 7), site(b, 7, 2)]);
  check(await definition(site(b, 7)), [site(b, 5)]);
  check(await definition(site(b, 7, 3)), [declaration]);
  check(await refs(site(b, 8, 1)), [site(b, 8), site(b, 8, 1), site(b, 9)]);
  const values = [site(b, 4), site(b, 6), site(b, 6, 1), site(b, 7, 1)];
  check(await refs(site(b, 4)), values);
  check(await highlights(site(b, 6)), values.map(({range}, i) => ({range, kind: i < 2 ? 3 : 2})));
  assert.deepEqual(await refs(site(b, 10)), []);
  for (const line of [10, 13])
    for (const index of [0, 1]) assert.equal(await definition(site(b, line, index)), null);

  // Retire the previous declaration and uses even if unchanged regions
  // are moved rather than parsed again. Keep distinct duplicate sites.
  const start = {line: 0, character: 0};
  change(a, '; moved\n', 2, {start, end: start});
  source.set(a, '; moved\n' + provider);
  check(await refs(first), [site(a, 3), site(a, 3, 1), ...calls]);
  check(await definition(fromAlias), [site(a, 3)]);
  open(c, duplicate);
  check((await symbols()).filter(s => s.name === 'convert').map(s => s.location), [site(a, 3), site(c, 1)]);
  assert(!(await pull(b)).some(d => d.code === 'invalid-arity' && d.range.start.line === 3));
  close(c);
  change(a, replacement, 3);
  assert.deepEqual(await refs(first), []);
  close(a);
  close(b);

  open(c, spaces);
  source.set(c, spaces);
  const cell = (line, i) => site(c, line, i, 'cell');
  check(await refs(cell(0)), [cell(0), cell(4, 2), cell(5)]);
  check(await refs(cell(4)), [cell(1), cell(4), cell(5, 1), cell(8)]);
  check(await refs(cell(2)), [cell(2), cell(5, 2), cell(7)]);
  check(await refs(cell(3)), [cell(3), cell(4, 1), cell(7, 1), cell(9), cell(9, 1)]);
  check(await refs(cell(6), false), [cell(6, 1), cell(6, 2), cell(6, 3)]);
  check(await refs(cell(11)), [cell(10), cell(11)]);
  check(await definition(cell(4, 1)), [cell(3)]);
  check(await definition(cell(5, 2)), [cell(2)]);
  check(await definition(cell(8)), [cell(1)]);
  check(await definition(cell(11)), [cell(10)]);
  change(c, forms, 2);
  source.set(c, forms);
  const entry = (line, i) => site(c, line, i, 'entry');
  check(await refs(entry(0)), [entry(0), entry(1), entry(1, 2), entry(3, 1), entry(4, 1), entry(5, 2)]);
  check(await refs(entry(1, 1)), [entry(1, 1), entry(2)]);
  check(await definition(entry(1, 2)), [entry(0)]);
  check(await refs(entry(3)), [entry(3), entry(3, 2)]);
  check(await refs(entry(4)), [entry(4), entry(4, 2)]);
  check(await refs(entry(5)), [entry(5), entry(5, 1), entry(6)]);
  close(c);
}
