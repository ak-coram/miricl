// node --experimental-wasm-wasmfx benchmarks/run-constructor-phases.mjs IMAGE|sbcl small|ordinary
import {runLispBenchmark} from './run-lisp-benchmark.mjs';

const [runtime, scope, ...rest] = process.argv.slice(2);
if (!runtime || !['small', 'ordinary'].includes(scope) || rest.length) {
  throw Error('Expected IMAGE|sbcl and small|ordinary');
}
await runLispBenchmark(runtime, new URL('constructor-phases.lisp', import.meta.url),
  `(cl-bench.clos::run-constructor-phases ${scope === 'ordinary' ? 't' : 'nil'})`, 'ROUND|2',
  [new URL('cl-bench/files/clos.lisp', import.meta.url)]);
