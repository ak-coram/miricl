import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';

export function assertWarnings(text, diagnostics, ...expected) {
  const lines = text.split(/\r?\n/u);
  const actual = diagnostics.map(({code, severity, range: {start, end}}) => {
    assert.equal(severity, 2, code);
    assert.equal(end.line, start.line, code);
    return [code, lines[start.line].slice(start.character, end.character)];
  });
  assert.deepEqual(actual.sort(), expected.sort(), text);
}

export default async function resolution({open, change, close, pull, vm}) {
  const uri = 'file:///cl-resolution.lisp', provider = 'file:///cl-provider.lisp';
  const [, example, known, fn, value, macro, live, clear, scopes, clean] =
    readFileSync(new URL('./lsp/cl-resolution.lisp', import.meta.url), 'utf8').split(/^;;; [a-z]+\r?\n/mu);
  const missingCall = ['undefined-function', 'asdasda'];
  const missingValue = ['undefined-variable', 'sdasdasds'];
  const check = async (...expected) => assertWarnings(example, await pull(uri), ...expected);

  // Keep the caller unchanged as definitions in another buffer come and go.
  open(uri, example);
  await check(missingCall, missingValue);
  open(provider, fn);
  await check(missingValue);
  change(provider, value, 2);
  await check(missingCall);
  change(provider, macro, 3);
  await check();
  close(provider);
  await check(missingCall, missingValue);

  // The same lookup dependencies also change without document notifications.
  await vm.evaluateAsync(live, {eof: true});
  await check(missingCall);
  await vm.evaluateAsync(fn, {eof: true});
  await check();
  await vm.evaluateAsync(clear, {eof: true});
  await check(missingCall, missingValue);
  change(uri, known, 2);
  assertWarnings(known, await pull(uri), missingValue);
  // Distinguish each unresolved occurrence by its spelling, even when the
  // same symbol also occurs at a binding site or in the other namespace.
  change(uri, scopes, 3);
  assertWarnings(scopes, await pull(uri),
    ['undefined-variable', 'PRIOR'], ['undefined-function', 'VISIT'],
    ['undefined-function', 'VALUE-ONLY'], ['undefined-variable', 'CALL-ONLY'],
    ['undefined-variable', 'SCOPED'], ['undefined-function', 'MISSING-REFERENCE'],
    ['undefined-variable', 'UNKNOWN-ARG'], ['undefined-variable', 'ISOLATED']);
  change(uri, clean, 4);
  assert.deepEqual(await pull(uri), []);
  close(uri);
}
