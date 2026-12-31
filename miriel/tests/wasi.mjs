import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import {closeSync, openSync, readFileSync} from 'node:fs';
import {fileURLToPath} from 'node:url';

const image = process.argv[2] ?? fileURLToPath(new URL('../../build/miriel/miriel-repl.wasm', import.meta.url));

async function terminal(input, status = 0, options = []) {
  const pipe = typeof input === 'string';
  const child = spawn(process.env.WASMTIME || 'wasmtime',
    ['run', '-W', 'stack-switching=y', '-S', 'p3=y', '-S', 'http=y', ...options, image],
    {stdio: [pipe ? 'pipe' : input, 'pipe', 'pipe'], timeout: 180000});
  const closed = once(child, 'close');
  let output = '', errors = '';
  child.stdout.setEncoding('utf8').on('data', chunk => {output += chunk;});
  child.stderr.setEncoding('utf8').on('data', chunk => {errors += chunk;});
  if (pipe) child.stdin.end(input);
  const [code, signal] = await closed;
  assert.equal(code, status, `Wasmtime exited with ${signal ?? code}.\n${output}\n${errors}`);
  assert.doesNotMatch(errors, /wasm trap|wasm backtrace/iu);
  return output.replaceAll('\r\n', '\n');
}

const transcript = readFileSync(new URL('wasi.el', import.meta.url), 'utf8');
const input = transcript.trimEnd().replace(/\r?\n/gu, '\r\n') + '\r\n(+ 1';
const output = await terminal(input, 0, ['--dir', import.meta.dirname + '::/tests']);
for (const part of ['(:wasi :wasi t nil)', 'standalone-wasi', 'More than one sexp', '(bound nil)', '...> 42\n',
  'recover here', '(42 30 20)', '("árvíz" "\\\"quoted\\\"" "a\\\\b" "🍓")', '(4 5)', '(nil 7)',
  'matched', 'unavailable', '("Add to N." (1 . 2) 10 "N=4" 8 8)',
  'ELISP> 55\n', '(after-load 42)', '(slot 9)', 'end-of-file']) {
  assert(output.includes(part), `Missing ${part}\n${output}`);
}

// An unmarked file is lexical when submitted as terminal input.
const fd = openSync(new URL('scope.el', import.meta.url), 'r');
try {
  // The tests directory contains a different collections.el. It must
  // never replace the native library during startup.
  const redirected = await terminal(fd, 0, ['--dir', import.meta.dirname + '::/miriel']);
  assert.match(redirected, /\(11 11\)/u);
  assert.doesNotMatch(redirected, /Eval error/u);
} finally {
  closeSync(fd);
}

// WASI command status is a success/error variant. Cleanup must still run.
const quit = await terminal('(unwind-protect (miriel-quit 7) (princ "cleanup"))\n42\n', 1);
assert.match(quit, /cleanup\s*$/u);
console.log('miriel WASI passed HIR evaluation, libraries, history, Unicode, recovery, EOF and exit.');
