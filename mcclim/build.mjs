// node mcclim/build.mjs [silex|core|browser|demo] [runtime.wasm]
import fs from 'node:fs/promises';
import path from 'node:path';
import {createHash} from 'node:crypto';
import {loadMiricl} from '../scripts/miricl-loader.mjs';
import {collectCompilationStatistics} from '../scripts/compilation-statistics.mjs';
import {mcclimFiles, root} from './files.mjs';
const mode = process.argv[2] ?? 'core';
if (!['silex', 'core', 'browser', 'demo'].includes(mode)) throw new Error('Expected silex, core, browser or demo.');
const runtime = await fs.readFile(process.argv[3] ?? path.join(root, '../miricl.wasm'));
const files = await mcclimFiles();
const buildSource = await fs.readFile(path.join(root, 'build.lisp'), 'utf8');
const hash = createHash('sha256').update(runtime).update(buildSource);
for (const [name, bytes] of [...files].sort(([a], [b]) => a.localeCompare(b))) hash.update(name).update(bytes);
const cacheDirectory = path.join(root, 'build/cache', hash.digest('hex'));
const cachedFiles = new Set();
const libraryParts = [];
const vm = await loadMiricl(runtime, {onOutput: text => {
  for (const match of text.matchAll(/Loading #P"(\/cache\/[^"\n]+\.wasm)"/gu)) cachedFiles.add(match[1]);
  process.stdout.write(text);
}});
async function evaluate(source) {
  const result = await vm.evaluateAsync(source, {eof: true});
  if (result.output) process.stdout.write(result.output);
}
try {
  for (const [name, bytes] of files) vm.mountFile(name, bytes);
  let cached = false;
  async function mountCache(directory, guest) {
    for (const entry of await fs.readdir(directory, {withFileTypes: true})) {
      const file = path.join(directory, entry.name), name = `${guest}/${entry.name}`;
      if (entry.isDirectory()) await mountCache(file, name);
      else {
        vm.mountFile(name, await fs.readFile(file));
        cached = true;
      }
    }
  }
  try {await mountCache(cacheDirectory, '/cache');} catch (error) {if (error.code !== 'ENOENT') throw error;}
  vm.mountFile('/miricl-asdf.wasm', await fs.readFile(path.join(root, '../miricl-asdf.wasm')));
  await evaluate('(load "/miricl-asdf.wasm") (setq miricl-compiler:*compile-evaluations* nil) (values)');
  const workload = {workload: 'mcclim', workloadScope: 'application', compilationMode: 'mixed'};
  await collectCompilationStatistics(vm, {...workload, phase: 'compile and load compatibility files'}, async () => {
    for (const name of ['platform', 'mop', 'gray-streams', 'garbage']) {
      const file = `/port/compatibility/${name}`;
      await evaluate(`(compile-file "${file}.lisp") (load "${file}.wasm") (values)`);
      libraryParts.push(await vm.readFile(`${file}.wasm`));
    }
  });
  await evaluate(buildSource);
  const traceSource = process.env.MCCLIM_TRACE ? 't' : 'nil';
  const traceMethods = process.env.MCCLIM_METHOD_TRACE ? 't' : 'nil';
  await evaluate(`(configure-mcclim-build ${traceSource} ${traceMethods})`);
  const system = {silex: 'silex', core: 'clim-core', browser: 'mcclim-browser', demo: 'clim-examples'}[mode];
  await collectCompilationStatistics(vm, {...workload, phase: `${system}: guest ASDF compilation and load`,
    reason: cached ? 'ASDF can reuse local FASLs. Counts cover only this run.' : undefined},
    () => evaluate(`(asdf:load-system "${system}") (values)`));
  for (const file of cachedFiles) libraryParts.push(await vm.readFile(file));
  const library = path.join(root, `build/mcclim-${mode}-library.wasm`);
  await fs.mkdir(path.dirname(library), {recursive: true});
  await fs.writeFile(library, Buffer.concat(libraryParts.map((bytes, index) =>
    Buffer.from(index === 0 ? bytes : bytes.subarray(8)))));
  console.log(`Wrote standalone library ${library} (${libraryParts.length} FASLs, no ASDF).`);
  if (mode === 'core') {
    // Development checkpoint; the distributable image will be rebuilt from
    // the library's FASLs without the build-time ASDF environment.
    const target = path.join(root, 'build/mcclim-core.wasm');
    await fs.writeFile(target, vm.saveImage());
    console.log(`Wrote development checkpoint ${target}.`);
  }
  console.log(`McCLIM ${mode} loaded successfully.`);
} catch (error) {
  console.error(error.message, error.output ?? '', error.backtrace ?? '');
  if (process.env.MCCLIM_TRACE) {
    try {console.error((await vm.evaluateAsync('(let ((*print-length* 100) (*print-level* 6)) (prin1 cl-user::*mcclim-top-form*) (values))', {eof: true})).output);} catch {}
  }
  process.exitCode = 1;
} finally {
  for (const name of cachedFiles) {
    const target = path.join(cacheDirectory, name.slice('/cache/'.length));
    await fs.mkdir(path.dirname(target), {recursive: true});
    await fs.writeFile(target, await vm.readFile(name));
  }
  vm.close();
}
