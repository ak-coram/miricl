// Compile ACL2's complete dynamic interface to native Wasm.
import fs from 'node:fs/promises';
import path from 'node:path';
import {fileURLToPath} from 'node:url';
import {createHash} from 'node:crypto';
import {execFileSync} from 'node:child_process';
import {loadMiricl} from './miricl-loader.mjs';
import {portAcl2Source} from '../acl2/host.mjs';
import {checkBuildPaths} from '../acl2/build-paths.mjs';
import {startWasmProfile} from './wasm-profile.mjs';
import {collectCompilationStatistics, writeCompilationStatistics} from './compilation-statistics.mjs';

const sha256 = bytes => createHash('sha256').update(bytes).digest('hex');

export function mountPortableInput(vm, bytes) {
  vm.mountFile('/acl2-input.wasm', bytes);
  return {inputBytes: bytes.length, inputSha256: sha256(bytes)};
}

export function createAcl2NativeBuild(onStage = () => {}) {
  let count = 0;
  const imports = {acl2Build: {
    progress(file, compiled) {
      count = compiled;
      if (count % 500 === 0) console.log(`ACL2 native: ${file}, ${count} initializers`);
    },
  }};
  async function compile(vm, {image, revision, input, files, sourceLoaded = false}) {
    const stages = [];
    let stage = 'runtime';
    const started = performance.now();
    const heartbeat = setInterval(() => console.log(`ACL2 native: ${stage} (${count} initializers, ${Math.round((performance.now() - started) / 1000)} s)`), 30000);
    async function evaluate(name, compilationMode, source) {
      stage = name;
      onStage(name);
      console.log(`ACL2 native: ${name}`);
      const start = performance.now();
      const profile = process.env.MIRICL_ACL2_PROFILE_DIRECTORY
        && new RegExp(process.env.MIRICL_ACL2_PROFILE_PHASE ?? 'compile native code').test(name)
        ? await startWasmProfile(vm, image,
          path.join(process.env.MIRICL_ACL2_PROFILE_DIRECTORY, name.replaceAll(/[^a-z0-9-]+/gi, '-'))) : null;
      try {
        await collectCompilationStatistics(vm,
          {workload: 'acl2', workloadScope: 'application', phase: name, compilationMode},
          () => vm.evaluateAsync(source, {eof: true}));
        stages.push({name, milliseconds: Math.round(performance.now() - start)});
      } finally {if (profile) await profile();}
    }
    try {
      if (sourceLoaded) {
        await evaluate('retain source environment', 'mixed', '(acl2::proclaim-optimize) (values)');
      } else {
        await evaluate('loader', 'mixed', `
          (setq *default-pathname-defaults* #P"/acl2/")
          (pushnew :cltl2 *features*) (pushnew :unix *features*)
          (load "init.lisp") (acl2::proclaim-optimize) (values)`);
      }
      await evaluate('compact dynamic environment', 'none', `
        (progn
          (miricl-compiler:shake-file "/acl2-input.wasm" "/acl2-output.wasm"
            :strip nil :report "/acl2-retention.txt")
          (delete-file "/acl2-input.wasm") (values))`);
      const driver = await fs.readFile(new URL('../acl2/native-bundle.lisp', import.meta.url), 'utf8');
      await evaluate('compile native code', 'native',
        driver + (sourceLoaded ? '\n(cl-user::emit-acl2-bundle nil)' : '\n(cl-user::emit-acl2-bundle t)'));
      const native = await vm.readFile('/acl2-output.wasm');
      new WebAssembly.Module(native);
      await fs.mkdir(path.dirname(files.output), {recursive: true});
      await fs.writeFile(files.output, native);
      if (files.runtime) await fs.writeFile(files.runtime, image);
      await fs.writeFile(files.retention, await vm.readFile('/acl2-retention.txt'));
      await fs.writeFile(files.optimization, JSON.stringify({
        revision, imageSha256: sha256(image), coreSha256: sha256(native), backend: 'native-wasm', runtimeFile: 'runtime.wasm',
        ...input, outputBytes: native.length, stages, initializers: count,
        buildEnvironment: sourceLoaded ? 'source-loaded' : 'eager-native',
        initializedWorld: false, retainedInterface: 'complete dynamic ACL2 prover',
        optimizer: 'miricl-compiler:shake-file + compile-native-bundle', strip: false,
      }, null, 2) + '\n');
      await writeCompilationStatistics({workload: 'acl2', workloadScope: 'application',
        phase: 'native output', compilationMode: 'native', status: 'complete', recordType: 'measurement', counters: [],
        runtimeBytes: image.length, inputBytes: input.inputBytes, outputBytes: native.length});
      console.log(`Native ACL2: ${native.length} bytes (${files.output}).`);
    } catch (error) {
      console.error(`ACL2 native failed during ${stage}:`, error.message, error.backtrace);
      throw error;
    } finally {clearInterval(heartbeat);}
  }
  return {imports, compile};
}

if (process.argv[1] && path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const [imagePath = 'miricl.wasm', inputPath = 'build/acl2/acl2.wasm',
    output = 'build/acl2/acl2-native.wasm'] = process.argv.slice(2);
  const files = checkBuildPaths({image: imagePath, portable: inputPath, native: output, standalone: true});
  const upstream = path.resolve('vendor/acl2');
  const revision = execFileSync('git', ['-C', upstream, 'rev-parse', 'HEAD'], {encoding: 'utf8'}).trim();
  const image = await fs.readFile(path.resolve(imagePath));
  const build = createAcl2NativeBuild();
  const vm = await loadMiricl(image, {imports: build.imports});
  try {
    for (const entry of await fs.readdir(upstream, {withFileTypes: true})) {
      if (!entry.isFile() || entry.name === '.git') continue;
      vm.mountFile(`/acl2/${entry.name}`, portAcl2Source(entry.name,
        await fs.readFile(path.join(upstream, entry.name)), {revision}));
    }
    vm.mountFile('/acl2/miricl-host.lisp', await fs.readFile('acl2/miricl-host.lisp'));
    const input = mountPortableInput(vm, await fs.readFile(path.resolve(inputPath)));
    await build.compile(vm, {image, revision, input, files});
  } finally {vm.close();}
}
