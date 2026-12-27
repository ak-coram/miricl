// Compile portable algebra sources during packaging, rather than on first use.
import fs from 'node:fs/promises';
import path from 'node:path';
import {createHash} from 'node:crypto';
import {fricasFiles} from './fricas-files.mjs';
import {createFriCAS, lispString} from './fricas.mjs';
import {collectCompilationStatistics, writeCompilationStatistics} from './compilation-statistics.mjs';

export async function prepareFriCASLibraries(image, core, native, output) {
  const {files} = fricasFiles(path.resolve(native));
  const sources = files.filter(([name]) => name.startsWith('/fricas/algebra/') && name.endsWith('.lsp'));
  const hash = createHash('sha256').update('miricl-fricas-native-fasl-v1\0').update(image).update(core);
  for (const [name, bytes] of sources) hash.update(name).update(bytes);
  const fingerprint = hash.digest('hex');
  const cache = path.join(output, fingerprint);
  await fs.mkdir(cache, {recursive: true});
  const manifestPath = path.join(output, 'manifest.json');
  const compiled = [], missing = [];
  for (const [index, [source]] of sources.entries()) {
    const name = path.basename(source, '.lsp') + '.wasm';
    const target = '/fricas/algebra/' + name;
    const bytes = await fs.readFile(path.join(cache, name)).catch(() => null);
    compiled.push([target, bytes]);
    if (!bytes) missing.push({index, source, target, name});
  }
  // Keep the archive in source order. Collect all cache misses together
  // so reporting costs one snapshot per compiler session.
  const stage = {workload: 'fricas', workloadScope: 'application', compilationMode: 'mixed',
    phase: 'compile and load algebra libraries'};
  const cached = sources.length - missing.length;
  if (cached) await writeCompilationStatistics({...stage, status: 'cached', counters: [],
    reason: `Reused ${cached} of ${sources.length} algebra libraries.`});
  if (missing.length) {
    const session = await createFriCAS(image, core, files);
    async function compileLibraries() {
      for (const {index, source, target, name} of missing) {
        if (index % 25 === 0) console.log(`FriCAS algebra: ${index + 1}/${sources.length} (${name})`);
        try {
          await session.vm.evaluateAsync(`
            (compile-file ${lispString(source)} :output-file ${lispString(target)} :compact t)
            (load ${lispString(target)})
            (miricl-compiler:compile-native-bundle ${lispString(target)} ${lispString(target)})
            (values)`, {eof: true});
        } catch (error) {error.message = `${source}: ${error.message}`; throw error;}

        const bytes = await session.vm.readFile(target);
        await fs.writeFile(path.join(cache, name + '.tmp'), bytes);
        await fs.rename(path.join(cache, name + '.tmp'), path.join(cache, name));
        compiled[index][1] = bytes;
      }
    }
    try {
      await session.vm.evaluateAsync('(miricl-compiler::ensure-compiler) (values)', {eof: true});
      await collectCompilationStatistics(session.vm, stage, compileLibraries);
    } finally {session.close();}
  }
  await fs.writeFile(manifestPath, JSON.stringify({fingerprint, files: compiled.length}, null, 2) + '\n');
  return compiled;
}

if (process.argv[1] && path.resolve(process.argv[1]) === import.meta.filename) {
  const [image = 'miricl.wasm', core = 'build/fricas/fricas-optimized.wasm',
    native = 'build/fricas/native', output = 'build/fricas/algebra'] = process.argv.slice(2);
  const files = await prepareFriCASLibraries(await fs.readFile(image), await fs.readFile(core), native, output);
  console.log(`Prepared ${files.length} FriCAS algebra libraries in ${output}.`);
}
