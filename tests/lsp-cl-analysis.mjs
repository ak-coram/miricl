import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {assertWarnings} from './lsp-cl-resolution.mjs';

export default async function({open, change, close, pull}) {
  const uri = 'file:///cl-analysis.lisp';
  const source = await readFile(new URL('lsp/cl-analysis.lisp', import.meta.url), 'utf8');
  const lines = source.split('\n');
  open(uri, source);
  const diagnostics = await pull(uri);
  const warnings = diagnostics.filter(item => item.code === 'invalid-arity');
  const marked = new Map();
  for (const [line, text] of lines.entries()) {
    const name = text.match(/; invalid-arity (\S+)/)?.[1];
    if (name) marked.set(line, name);
  }
  for (const {range: {start, end}} of warnings) {
    const text = lines[start.line];
    assert.equal(start.line, end.line, text);
    assert.equal(text.slice(start.character, end.character), marked.get(start.line), text);
    marked.delete(start.line);
  }
  assert.ok(!marked.size, 'Missing arity diagnostics on ' +
    JSON.stringify([...marked.keys()].map(line => lines[line])) + ' in ' + JSON.stringify(diagnostics));

  // Reader computations, macro definitions and their invocations stay opaque.
  change(uri, "(defmacro hide-form (&rest body) (declare (ignore body)) nil)\n" +
    "(flet ((visit (x) x)) (hide-form (visit)) (visit #.(error \"reader ran\")))", 2);
  assert.ok(!(await pull(uri)).some(item => item.code === 'invalid-arity'));
  change(uri, '(flet ((visit (x) x)) (visit))', 3);
  assert.ok((await pull(uri)).some(item => item.code === 'invalid-arity'));
  change(uri, '(flet ((visit (x) x)) (visit 1))', 4);
  assert.ok(!(await pull(uri)).some(item => item.code === 'invalid-arity'));
  const typed = await readFile(new URL('lsp/cl-types.lisp', import.meta.url), 'utf8');
  change(uri, typed, 5);
  const results = await pull(uri);
  const expected = typed.split('\n').flatMap((text, line) => {
    const [source, marker, code = 'type-mismatch'] = text.split(' ; ');
    return marker ? [[line, code, source.lastIndexOf(marker), marker]] : [];
  });
  assert.deepEqual(results.map(({code, range: {start, end}}) => {
    assert.equal(start.line, end.line);
    return [start.line, code, start.character, typed.split('\n')[start.line].slice(start.character, end.character)];
  }), expected);
  assert(results.some(item => item.message.includes('(character) of char-code')));
  const caller = 'file:///typed-calls.lisp';
  const call = '(parse-tag 7)';
  open(caller, call);
  assert.equal((await pull(caller))[0]?.code, 'type-mismatch');
  change(uri, '(declaim (ftype (function (integer) t) parse-tag))', 6);
  assert.deepEqual(await pull(caller), []);
  change(uri, '(declaim (ftype (function (character) t) parse-tag))', 7);
  assert.equal((await pull(caller))[0]?.code, 'type-mismatch');
  close(uri);
  assertWarnings(call, await pull(caller), ['undefined-function', 'parse-tag']);
  close(caller);
}
