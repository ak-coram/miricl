// Compact the complete dynamic FriCAS environment with MIRICL's optimizer.
import fs from 'node:fs/promises';
import path from 'node:path';
import {createHash} from 'node:crypto';
import {loadMiricl} from './miricl-loader.mjs';
import {fricasFiles} from './fricas-files.mjs';
import {measureWasm} from './wasm-size.mjs';
import {collectCompilationStatistics, writeCompilationStatistics} from './compilation-statistics.mjs';

const [image = 'miricl.wasm', input = 'build/fricas/fricas.wasm',
  output = 'build/fricas/fricas-optimized.wasm'] = process.argv.slice(2);
const publishCompressed = process.env.MIRICL_PUBLISH_COMPRESSED === 'true';
const original = await fs.readFile(input);
const compilerImage = await fs.readFile(image);
const stages = [];
let initializers = 0;
const vm = await loadMiricl(compilerImage, {imports: {build: {
  progress(count) {initializers = count; if (count % 1000 === 0) console.log(`FriCAS: compiled ${count} initializers`);},
}}});
async function phase(name, compilationMode, source) {
  const cpu = process.cpuUsage();
  const start = performance.now();
  await collectCompilationStatistics(vm, {workload: 'fricas', workloadScope: 'application', phase: name, compilationMode},
    () => vm.evaluateAsync(`(progn ${source} (values))`, {eof: true}));
  const milliseconds = Math.round(performance.now() - start);
  const elapsed = process.cpuUsage(cpu);
  stages.push({name, milliseconds, cpuMilliseconds: (elapsed.user + elapsed.system) / 1000});
  console.log(`FriCAS: ${name} completed in ${(milliseconds / 1000).toFixed(1)} s`);
}
try {
  vm.mountFile('/fricas-input.wasm', original);
  const {files} = fricasFiles(path.resolve(process.argv[5] ?? 'build/fricas/native'));
  for (const [name, bytes] of files) vm.mountFile(name, bytes);
  // A REPL can call any FriCAS function and load packages using its macros.
  // Preserve that interface while pooling constants, compacting the graph,
  // and removing the optional compiler/source index.
  await phase('compact portable input', 'none', `
    (miricl-compiler:shake-file "/fricas-input.wasm" "/fricas-output.wasm"
      :strip nil :report "/fricas-retention.txt")`);
  await phase('load build environment', 'mixed', `
    (load "/fricas/lisp/fricas-package.lisp")
    (load "/fricas-output.wasm")
    (js:define-import native-build-progress ("build" "progress") (:i32) :void)`);
  await phase('compile native code', 'native', `
    (miricl-compiler:compile-native-bundle "/fricas-output.wasm" "/fricas-output.wasm"
      :progress (lambda (file count) (declare (ignore file)) (native-build-progress count)))`);
  const bytes = await vm.readFile('/fricas-output.wasm');
  if (!WebAssembly.validate(bytes))
    throw new Error('FriCAS optimization did not produce a valid native bundle.');
  await fs.mkdir(path.dirname(output), {recursive: true});
  await fs.writeFile(output, bytes);
  await fs.writeFile(path.join(path.dirname(output), 'retention.txt'), await vm.readFile('/fricas-retention.txt'));
  await fs.writeFile(path.join(path.dirname(output), 'optimization.json'), JSON.stringify({
    inputBytes: original.length, outputBytes: bytes.length, stages, initializers,
    inputSha256: createHash('sha256').update(original).digest('hex'),
    imageSha256: createHash('sha256').update(compilerImage).digest('hex'),
    outputSha256: createHash('sha256').update(bytes).digest('hex'),
    image: measureWasm(image, {compression: publishCompressed ? 'published' : undefined}),
    output: measureWasm(output, {compression: publishCompressed ? 'write' : undefined}), node: process.version,
    retainedInterface: 'complete dynamic FriCAS environment',
    optimizer: 'miricl-compiler:shake-file + compile-native-bundle', backend: 'native-wasm', strip: false,
  }, null, 2) + '\n');
  await writeCompilationStatistics({workload: 'fricas', workloadScope: 'application',
    phase: 'native output', compilationMode: 'native', status: 'complete', recordType: 'measurement', counters: [],
    runtimeBytes: compilerImage.length, inputBytes: original.length, outputBytes: bytes.length});
  console.log(`Optimized FriCAS: ${original.length} → ${bytes.length} bytes (${output}).`);
} finally {vm.close();}
