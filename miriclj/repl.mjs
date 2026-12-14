// Standalone Node terminal for the downloadable image. Use the same Clojure
// reader, prompts and recovery as the WASI terminal, including over Emacs pipes.
import {readFile} from 'node:fs/promises';
import {createInterface} from 'node:readline';
import {loadMiricl} from './miricl-loader.mjs';

const asset = name => new URL(name, import.meta.url);
const write = text => process.stdout.write(text);
const vm = await loadMiricl(asset('miriclj-image.wasm.gz'), {onOutput: write});
async function evaluate(source) {
  const {output} = await vm.evaluateAsync(source, {eof: true});
  if (output) write(output);
}
try {
  vm.mountFile('/wasi-repl.lisp', await readFile(asset('wasi-repl.lisp')));
  await evaluate('(progn (load "/wasi-repl.lisp") (miriclj::wasi-repl-start))');
  const input = createInterface({input: process.stdin, output: process.stdout});
  for await (const line of input) {
    const escaped = line.replace(/["\\]/gu, '\\$&');
    await evaluate(`(miriclj::wasi-repl-line "${escaped}" 1048576)`);
  }
  await evaluate('(miriclj::wasi-repl-eof)');
} finally {
  vm.close();
}
