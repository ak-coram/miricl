import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';

export default async function({open, change, close, pull, capabilities}) {
  const uri = 'file:///cl-clauses.lisp';
  const text = readFileSync(new URL('./lsp/cl-clauses.lisp', import.meta.url), 'utf8');
  const {positionEncoding} = capabilities;
  const width = s => positionEncoding === 'utf-8' ? Buffer.byteLength(s)
    : positionEncoding === 'utf-32' ? [...s].length : s.length;
  open(uri, text);
  const results = await pull(uri);
  let repair;
  for (const [line, source] of text.split(/\r?\n/u).entries()) {
    const findings = results.filter(x => x.range.start.line === line && /^(loop|format)-/u.test(x.code));
    const marker = / ;; (\S+) (.+)$/u.exec(source);
    if (!marker) {
      assert.deepEqual(findings, [], source);
      continue;
    }
    const [, code, target] = marker;
    const start = source.slice(0, marker.index).lastIndexOf(target);
    assert.ok(start >= 0, source);
    const position = index => ({line, character: width(source.slice(0, index))});
    const range = {start: position(start), end: position(start + target.length)};
    const finding = findings.find(x => x.code === code);
    assert.deepEqual(finding?.range, range, source + ' ' + JSON.stringify(findings));
    if (source.includes('🎵')) repair = range;
  }
  // Replace only the failing directive, preserving the escaped quotes.
  change(uri, '~D', 2, repair);
  assert.ok(!(await pull(uri)).some(x => x.range.start.line === repair.start.line && x.code === 'format-arguments'));
  close(uri);
}
