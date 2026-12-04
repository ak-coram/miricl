// node --experimental-wasm-wasmfx benchmarks/run-string-hash.mjs IMAGE|sbcl SIZE COUNT PATTERN [table|equal|all]
import {runLispBenchmark} from './run-lisp-benchmark.mjs';

const [runtime, sizeArg, countArg, pattern, mode = 'all'] = process.argv.slice(2);
const size = Number(sizeArg), count = Number(countArg);
if (!runtime || !Number.isSafeInteger(size) || size < 1 ||
    !Number.isSafeInteger(count) || count < 1 || count > 4096 ||
    !['first', 'middle', 'last', 'moving', 'random'].includes(pattern) ||
    !['all', 'table', 'equal'].includes(mode)) {
  throw Error('Expected IMAGE|sbcl SIZE COUNT first|middle|last|moving|random [table|equal|all]');
}
const expression = `(string-bench-matrix ${size} ${count} :${pattern} :mode :${mode})`;
await runLispBenchmark(runtime, new URL('string-hash.lisp', import.meta.url), expression, 'STRING|');
