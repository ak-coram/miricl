import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';

export default async function rules({open, change, close, pull}) {
  for (const name of ['usage', 'structure', 'calls', 'class-checks', 'packages']) {
    const uri = 'file:///cl-' + name + '.lisp';
    const text = readFileSync(new URL('./lsp/cl-' + name + '.lisp', import.meta.url), 'utf8');
    open(uri, text);
    const lines = text.split(/\r?\n/u);
    const expected = lines.flatMap((source, line) => {
      const marker = / ;; (\S+) (.+)$/u.exec(source);
      if (!marker) return [];
      const [, code, target] = marker;
      const start = source.slice(0, marker.index).lastIndexOf(target);
      assert(start >= 0, source);
      return [[line, code, start, target]];
    });
    const codes = new Set(expected.map(x => x[1]));
    const diagnostics = await pull(uri);
    const actual = diagnostics.filter(x => codes.has(x.code)).map(({code, range: {start, end}}) =>
      [start.line, code, start.character, lines[start.line].slice(start.character, end.character)]);
    assert.deepEqual(actual, expected, uri);
    close(uri);
  }
  const uri = 'file:///binding-user.lisp', defs = 'file:///specials.lisp';
  open(uri, '(let ((buffer-local 1)) 2)');
  const unused = async () => (await pull(uri)).some(x => x.code === 'unused-variable');
  assert(await unused());
  open(defs, '(declaim (special buffer-local))');
  assert(!await unused());
  close(defs);
  assert(await unused());
  change(uri, '(let ((buffer-local 1)) buffer-local)', 2);
  assert(!await unused());
  close(uri);
}
