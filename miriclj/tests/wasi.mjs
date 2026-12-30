import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import {closeSync, openSync, readFileSync} from 'node:fs';
import {fileURLToPath} from 'node:url';
import {readForms} from './nrepl/wire.mjs';
import {portable} from './portable.mjs';

const image = process.argv[2] ?? fileURLToPath(new URL('../../build/miriclj/miriclj-repl.wasm', import.meta.url));
const examples = new URL('../../repl/miriclj/examples/', import.meta.url);
const example = name => readFileSync(new URL(name, examples), 'utf8');
const modules = await readForms('../js-modules.clj');
const pprint = await readForms('../pprint.clj');
const quit = await readForms('../quit.clj');
const input = [
  example('ledger.clj'), example('interval.clj'),
  '(def visits 0)',
  '(def visits (inc visits)) (+',
  '  40 visits)',
  '(get {} :absent "árvíz")',
  '(re-find #"([A-Z]+)-([0-9]+)" "ticket AZ-24")',
  '(missing-call 10)',
  example('diagnostics.clj'),
  '(let [quantity 7',
  '      bottles-per-box 6]',
  '  (* quantity bottles-per-box))',
  '(defn charge [x] (throw (ex-info "Over budget" {:amount x})))',
  '(charge 14)',
  '(miriclj.repl/trace)',
  '(miriclj.repl/trace :all)',
  '(lazy-seq (throw (ex-info "Too late" {})))',
  '(let [x 1) x)',
  '(if (js-available?) :unexpected-js-host :standalone-wasi)',
  modules.host,
  "(require '[clojure.core.async :as a])",
  '(let [c (a/chan)] (a/go (a/>! c :green-thread)) (a/<!! c))',
  '(try (js/Math.max 1 2) :unexpected-js-result (catch :default e :caught-unavailable-js))',
  modules.wasi, modules['wasi-await'], modules['wasi-pp'],
  pprint.previous, pprint.pp, pprint.wrap, pprint.lazy,
  '(try (throw (ex-info "missing" {})) (restart :supply [v] [:resumed v]) (handle ExceptionInfo e (invoke-restart :supply 42)))',
  '(post-transfer {:cash 20 :rail 1} [:cash :rail 3])',
  '(miriclj/load-library "/tests/wasi-packaged.lisp")',
  ...portable.map(name => '(load-file "/tests/core-' + name + '.clj")'),
  '(load-file "/main.clj")',
  readFileSync(new URL('repl-bindings.clj', import.meta.url), 'utf8'),
  '(inc',
].join('\n');
async function runTerminal(stdin, text, expectedStatus = 0, options = []) {
  const child = spawn(process.env.WASMTIME || 'wasmtime',
    ['run', '-W', 'stack-switching=y', '-S', 'p3=y', '-S', 'http=y', ...options, image],
    {stdio: [stdin, 'pipe', 'inherit'], timeout: 180000});
  const closed = once(child, 'close');
  let output = '';
  child.stdout.setEncoding('utf8').on('data', chunk => { output += chunk; });
  if (child.stdin) child.stdin.end(text);
  const [status, signal] = await closed;
  assert.equal(status, expectedStatus, `Wasmtime exited with ${signal ?? status}.\n${output}`);
  return output;
}

const output = await runTerminal('pipe', input, 0, ['--dir', import.meta.dirname + '::/tests',
  '--dir', fileURLToPath(new URL('project/', import.meta.url)) + '::/']);
for (const name of [...portable, 'project']) assert.ok(output.includes(':' + name + '-passed'), name + '\n' + output);
assert.match(output, /user=> :repl-bindings-passed/u);
assert.doesNotMatch(output, /No thread binding|Assert failed/iu);
assert.match(output, /user=>/u);
assert.match(output, /\[\[100 72 27 37\] \[100 100 100 100\]\]/u);
assert.match(output, /\[8 \[8 12 15\]\]/u);
assert.match(output, /\.\.\. 41\r?\n/u);
assert.match(output, /"árvíz"/u);
assert.ok(output.includes('["AZ-24" "AZ" "24"]'));
assert.match(output, /error \[resolution\][^\n]*missing-call/iu);
assert.match(output, /error \[resolution\][^\n]*quntity/iu);
assert.match(output, /local quantity/u);
const lines = input.split('\n');
const number = fragment => 1 + lines.findIndex(line => line.includes(fragment));
assert.ok(output.includes('<stdin>:' + number('quntity') + ':6'));
assert.match(output, /\.\.\. 42\r?\n/u);
assert.match(output, /error \[ex-info\].*Over budget/iu);
assert.ok(output.includes('<stdin>:' + number('Over budget') + ':18'));
assert.match(output, /user\/charge/u);
assert.equal(output.match(/Last terminal failure/gu)?.length, 2);
assert.match(output, /print-eval-result/u);
assert.match(output, /error \[delimiter\].*closing \)/iu);
assert.match(output, /user=> :standalone-wasi/u);
assert.match(output, /user=> \[:wasi false false true\]/u);
assert.match(output, /user=> :green-thread/u);
assert.match(output, /user=> :caught-unavailable-js/u);
assert.match(output, /user=> :no-javascript-modules/u);
assert.match(output, /user=> :no-js-await/u);
assert.match(output, /user=> :no-js-printer/u);
assert.match(output, /user=> \[:last \{:active true\}\]\r?\nuser=> \[:last \{:active true\}\]\r?\nnil/u);
assert.match(output, /:alpha \[10\s+20\s+30\]/u);
assert.match(output, /:lazy-passed/u);
assert.match(output, /user=> \[:resumed 42\]/u);
assert.match(output, /\{:cash 17 :rail 4\}/u);
assert.match(output, /Precompiled Clojure and interpreted input passed\.\r?\ntrue/u);
assert.equal(output.match(/error \[incomplete\]/giu)?.length, 1, output);
assert.match(output, /error \[incomplete\].*closing \)/iu);
assert.ok(output.includes('<stdin>:' + lines.length + ':1'));

const finished = await runTerminal('pipe', [quit.invalid, quit.keyword, quit.finish].join('\n'));
assert.match(finished, /error \[argument\].*integer status/iu);
assert.match(finished, /error \[arity\].*exit status/iu);
assert.match(finished, /user=> :exit\s+user=> :quit\s+user=> :cleanup\s*$/u);
const failed = await runTerminal('pipe', quit.status + '\n' + quit.keyword, 1);
assert.match(failed, /user=> :cleanup\s*$/u);

const file = openSync(new URL('ledger.clj', examples), 'r');
try {
  const redirected = await runTerminal(file);
  assert.match(redirected, /\[\[100 72 27 37\] \[100 100 100 100\]\]/u);
  assert.doesNotMatch(redirected, /error[ :]/iu);
} finally {
  closeSync(file);
}
console.log('WASI Clojure REPL passed examples, multiline input, Unicode, error recovery, and pipe and file EOF.');
