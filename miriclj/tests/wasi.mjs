import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import {closeSync, openSync, readFileSync} from 'node:fs';
import {fileURLToPath} from 'node:url';

const image = fileURLToPath(new URL('../../build/miriclj/miriclj-repl.wasm', import.meta.url));
const example = name => readFileSync(new URL('../examples/' + name, import.meta.url), 'utf8');
const input = [
  example('ledger.clj'), example('interval.clj'),
  '(def visits 0)',
  '(def visits (inc visits)) (+',
  '  40 visits)',
  '(get {} :absent "árvíz")',
  '(re-find #"([A-Z]+)-([0-9]+)" "ticket AZ-24")',
  '(missing-call 10)',
  '(if (js-available?) :unexpected-js-host :standalone-wasi)',
  '(try (js/Math.max 1 2) :unexpected-js-result (catch :default e :caught-unavailable-js))',
  '(try (throw (ex-info "missing" {})) (restart :supply [v] [:resumed v]) (handle ExceptionInfo e (invoke-restart :supply 42)))',
  '(post-transfer {:cash 20 :rail 1} [:cash :rail 3])',
  '(inc',
].join('\n');
async function runTerminal(stdin, text) {
  const child = spawn(process.env.WASMTIME || 'wasmtime',
    ['run', '-W', 'stack-switching=y', '-S', 'p3=y', image],
    {stdio: [stdin, 'pipe', 'inherit'], timeout: 180000});
  const closed = once(child, 'close');
  let output = '';
  child.stdout.setEncoding('utf8').on('data', chunk => { output += chunk; });
  if (child.stdin) child.stdin.end(text);
  const [status, signal] = await closed;
  assert.equal(status, 0, `Wasmtime exited with ${signal ?? status}.\n${output}`);
  return output;
}

const output = await runTerminal('pipe', input);
assert.match(output, /user=>/u);
assert.match(output, /\[\[100 72 27 37\] \[100 100 100 100\]\]/u);
assert.match(output, /\[8 \[8 12 15\]\]/u);
assert.match(output, /\.\.\. 41\r?\n/u);
assert.match(output, /"árvíz"/u);
assert.ok(output.includes('["AZ-24" "AZ" "24"]'));
assert.match(output, /Error:[^\n]*missing-call/iu);
assert.match(output, /user=> :standalone-wasi/u);
assert.match(output, /user=> :caught-unavailable-js/u);
assert.match(output, /user=> \[:resumed 42\]/u);
assert.match(output, /\{:cash 17 :rail 4\}/u);
assert.match(output, /Error:[^\n]*closing \)\s*$/iu);

const file = openSync(new URL('../examples/ledger.clj', import.meta.url), 'r');
try {
  const redirected = await runTerminal(file);
  assert.match(redirected, /\[\[100 72 27 37\] \[100 100 100 100\]\]/u);
  assert.doesNotMatch(redirected, /Error:/u);
} finally {
  closeSync(file);
}
console.log('WASI Clojure REPL passed examples, multiline input, Unicode, error recovery, and pipe and file EOF.');
