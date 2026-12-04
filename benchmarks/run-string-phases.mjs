// node --experimental-wasm-wasmfx benchmarks/run-string-phases.mjs IMAGE|sbcl
import {runLispBenchmark} from './run-lisp-benchmark.mjs';

const [runtime, ...extra] = process.argv.slice(2);
if (!runtime || extra.length) throw Error('Expected IMAGE|sbcl');
await runLispBenchmark(runtime, new URL('string-phases.lisp', import.meta.url), '(run-string-phases)', 'PHASE|');
