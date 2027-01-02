// Compile the shared Elisp archive in disposable editors. Only native bundles
// cross from the compiler VMs to the clean Node and browser checkpoints.
import {copyFile, mkdir, mkdtemp, readFile, rm, writeFile} from 'node:fs/promises';
import {availableParallelism, tmpdir} from 'node:os';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {deserialize} from 'node:v8';
import {isMainThread, parentPort, Worker, workerData} from 'node:worker_threads';
import {loadMiricl} from './miricl-loader.mjs';
import {gzipImage} from './image-gzip.mjs';
import {writeLibraries} from './mirimacs-archive.mjs';

export async function mountLibraryCompilerSources(vm) {
  for (const name of ['library-literals', 'compile-library']) {
    const file = '/mirimacs/' + name + '.lisp';
    vm.mountFile(file, await readFile(new URL('..' + file, import.meta.url)));
  }
}

export function libraryJobs(files, index, total) {
  // Use the entire archive, including generated files that become visible
  // only after preload. A compiler can retain compile-time loads, so its
  // ordered inputs must be independent of runner and worker counts.
  const groups = Map.groupBy(files, file => path.posix.dirname(file.name));
  if (!Number.isSafeInteger(index) || !Number.isSafeInteger(total) || index < 0 ||
      index >= total || total > groups.size) throw Error('Invalid library shard');

  // Give file count and source bytes equal weight across the archive.
  // Even a short file can load dependencies and needs its own native bundle.
  const bytes = files => files.reduce((sum, file) => sum + file.size, 0);
  const average = bytes(files) / files.length || 1;
  const job = (name, files) => ({name, files, size: bytes(files)});
  const cost = job => job.size + job.files.length * average;
  const largestFirst = (a, b) => cost(b) - cost(a);
  const jobs = [...groups].map(([name, files]) => job(name, files)).sort(largestFirst);

  // Keep related libraries together unless one directory can fill several
  // jobs as large as the next directory. Assign each file by its midpoint
  // to cut at the nearest file boundary without reordering or empty jobs.
  const parts = jobs.length > 1 ? Math.floor(cost(jobs[0]) / cost(jobs[1])) : 1;
  if (parts > 1 && jobs[0].files.length > 1) {
    const largest = jobs.shift();
    const target = cost(largest) / parts;
    let start = 0;
    const batches = Map.groupBy(largest.files, file => {
      const weight = file.size + average;
      const midpoint = start + weight / 2;
      start += weight;
      return Math.floor(midpoint / target);
    });
    let part = 0;
    for (const batch of batches.values()) jobs.push(job(largest.name + '#' + ++part, batch));
    jobs.sort(largestFirst);
  }

  // Schedule the largest jobs first on the least loaded runner.
  const loads = Array(total).fill(0);
  return jobs.filter(job => {
    const runner = loads.indexOf(Math.min(...loads));
    loads[runner] += cost(job);
    return runner === index;
  }).reverse();
}

async function runJobs(site, directory, archive, {checkpoints, files, dataRoot, data, component, peak}, jobs) {
  // Budget the observed peak of the entire preceding bootstrap (including
  // concurrent target builds) for each worker. Never start more than one per CPU.
  const count = Math.max(1, Math.min(availableParallelism(), Math.floor(process.availableMemory() / peak)));
  const active = new Set();
  function run(task) {
    return new Promise((resolve, reject) => {
      const worker = new Worker(new URL(import.meta.url), {workerData: {site, directory, archive, ...task}});
      active.add(worker);
      let result;
      worker.once('error', reject);
      worker.once('messageerror', reject);
      worker.once('message', value => {result = value;});
      worker.once('exit', code => {
        active.delete(worker);
        if (code || (task.target ? !(result instanceof Uint8Array) : result !== task.files.length))
          reject(Error('Incomplete library job for ' + (task.target ?? task.name) + ' (code ' + code + ')'));
        else resolve(result);
      });
    });
  }
  try {
    if (jobs) {
      const workers = Math.min(count, jobs.length);
      console.log('Compiling', jobs.reduce((n, job) => n + job.files.length, 0), 'Elisp libraries with', workers, 'workers');
      await Promise.all(Array.from({length: workers}, async () => {
        while (jobs.length) {
          const job = jobs.pop();
          console.log('Compiling', job.files.length, 'Elisp libraries in', job.name);
          // Compile-time dependencies such as org-persist create temporary
          // directories. Only the browser checkpoint has a private filesystem.
          await run({checkpoint: checkpoints.get('browser'), ...job});
        }
      }));
      return;
    }
    // Both installers consume every bundle. A missing file fails the build.
    const images = new Map();
    const targets = checkpoints.entries();
    await Promise.all(Array.from({length: Math.min(count, checkpoints.size)}, async () => {
      for (const [target, checkpoint] of targets) {
        console.log('Installing Elisp libraries for', target);
        images.set(target, await run({checkpoint, target, files, dataRoot, data}));
      }
    }));
    const installed = path.join(site, 'lisp.tar');
    if (archive !== installed) await copyFile(archive, installed);
    const {writeMcpAssets} = await import('./build-launcher.mjs');
    for (const [target, image] of images) {
      const filename = 'mirimacs-' + target + '.wasm';
      await writeFile(path.join(site, filename), image);
      console.log('Built', filename, image.length, 'bytes');
      if (target === 'browser') await writeFile(path.join(site, filename + '.gz'), gzipImage(image));
      if (target === 'node') await writeMcpAssets(path.join(site, 'mcp'), 'miriel', image, component);
    }
  } finally {
    if (jobs) jobs.length = 0;
    await Promise.allSettled([...active].map(worker => worker.terminate()));
  }
}

export async function buildLibraries(site, inputs, sources) {
  const directory = await mkdtemp(path.join(tmpdir(), 'mirimacs-libraries-'));
  try {
    const archive = path.join(directory, 'lisp.tar');
    await writeLibraries(archive, sources);
    await runJobs(site, directory, archive, inputs, libraryJobs(inputs.files, 0, 1));
    await runJobs(site, directory, archive, inputs);
  } finally {
    await rm(directory, {recursive: true, force: true});
  }
}

if (isMainThread && import.meta.main) {
  const [site, staging, shard, total] = process.argv.slice(2);
  const inputs = deserialize(await readFile(path.join(staging, 'editors.bin')));
  const directory = path.join(staging, 'libraries');
  const archive = path.join(site, 'lisp.tar');
  if (shard === 'install') await runJobs(site, directory, archive, inputs);
  else {
    // Deserialized views share the entire staging buffer. Each compiler
    // worker only needs a copy of the browser checkpoint.
    inputs.checkpoints.set('browser', new Uint8Array(inputs.checkpoints.get('browser')));
    await mkdir(directory, {recursive: true});
    await runJobs(site, directory, archive, inputs, libraryJobs(inputs.files, Number(shard), Number(total)));
  }
}

if (!isMainThread) {
  const {site, directory, archive, checkpoint, files, target, dataRoot, data} = workerData;
  const {decodeSource, editorImports, libraryReader} = await import(pathToFileURL(path.resolve(site, 'host.mjs')));
  const library = libraryReader(pathToFileURL(archive));
  const label = target ?? workerData.name;
  let vm, phase = 'restore', forbidden;
  async function source(name) {
    // The language test explicitly inserts the original text into a buffer.
    // Remember violations even if Elisp handles the resulting condition.
    if (target && !(phase === 'tests/languages' && name === 'language/ethiopic.el')) {
      forbidden = Error('Unexpected source read during ' + phase + ': ' + name);
      throw forbidden;
    }
    return decodeSource(await library(name), name);
  }
  const options = {imports: editorImports({source}), processDirectory: false,
    onOutput: text => process.stdout.write('[' + label + '] ' + text)};
  const read = file => readFile(new URL('..' + file, import.meta.url), 'utf8');
  const scripts = new Map();
  async function stage(name, file) {
    phase = file ? name + ' ' + file : name;
    const source = '/mirimacs/' + name + '.lisp';
    if (!scripts.has(source)) scripts.set(source, await read(source));
    const result = await vm.evaluateAsync(scripts.get(source), {source, eof: true});
    if (result.incomplete || result.quit) throw Error('Incomplete stage ' + phase);
  }
  try {
    vm = await loadMiricl(checkpoint, options);
    if (!target) {
      // Compile the helpers once per batch, inside its disposable editor.
      phase = 'mount library compiler';
      await mountLibraryCompilerSources(vm);
      await stage('library-compiler');
    }
    const manifest = new Map();
    for (const {name, index} of files) {
      const bundle = path.join(directory, index + '.wasm');
      if (target) {
        // Keep Lisp subdirectories and retain etc/ for bundled themes.
        const relative = name.startsWith(dataRoot) ? path.posix.relative(path.posix.dirname(dataRoot), name) : name;
        const file = '/.mirimacs/native/' + relative.replace(/\.el$/, '.wasm');
        if (!relative.endsWith('.el') || relative.split('/').some(part => !part || part === '.' || part === '..') ||
            manifest.has(file)) throw Error('Invalid or duplicate native library path ' + name);
        vm.mountFile(file, await readFile(bundle));
        manifest.set(file, name);
      } else {
        vm.mountFile('/mirimacs/library', Buffer.from(name + '\n'));
        await stage('emit-library', name);
        await writeFile(bundle, await vm.readFile('/mirimacs/library.wasm'), {flag: 'wx'});
      }
    }
    if (!target) {
      parentPort.postMessage(files.length);
    } else {
      vm.mountFile('/mirimacs/install', Buffer.from([...manifest].flat().join('\n') + '\n'));
      await stage('install-library');
      await stage('install-sessions');
      phase = 'save';
      const image = vm.saveImage();
      vm.close();
      // Restore the exact bytes for publication, without overriding the target.
      phase = 'restore';
      vm = await loadMiricl(image, options);
      for (const [file, bytes] of data)
        if (Buffer.compare(bytes, await vm.readFile(dataRoot + file))) throw Error('Data mismatch after restore: ' + file);
      vm.mountFile('/mirimacs/tests/libraries', Buffer.from(files.map(file => file.name).join('\n') + '\n'));
      await stage('tests/native-entry');
      await stage('tests/libraries');
      // Check loadup cleanup before the first Dired lookup in preload
      // registers its groups in custom-current-group-alist.
      await stage('tests/applications');
      await stage('tests/preload');
      for (const test of ['languages', 'faces', 'oclosure']) {
        phase = 'tests/' + test;
        const file = '/mirimacs/' + phase + '.el';
        const {value} = await vm.evaluateElisp(await read(file), {file, mode: 'native'});
        if (value !== test + '-ok') throw Error('Failed to restore ' + test);
      }
      if (forbidden) throw forbidden;
      parentPort.postMessage(image, [image.buffer]);
    }
  } catch (error) {
    throw Error(label + ' ' + phase + ': ' + (error.diagnostic?.text ?? error.message ?? error));
  } finally {vm?.close();}
}
