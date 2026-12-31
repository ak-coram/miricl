// Compile the shared Elisp archive in disposable editors. Only native bundles
// cross from the compiler VMs to the clean Node and browser checkpoints.
import {copyFile, mkdtemp, readFile, rm, writeFile} from 'node:fs/promises';
import {availableParallelism, tmpdir} from 'node:os';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {isMainThread, parentPort, Worker, workerData} from 'node:worker_threads';
import {loadMiricl} from './miricl-loader.mjs';
import {writeLibraries} from './mirimacs-archive.mjs';

export async function buildLibraries({checkpoints, site, sources, dataRoot, data}) {
  // Use the entire archive, including generated files that become visible
  // only after preload. Keep compilation order within a directory independent
  // of CPU count, so scheduling cannot change the available macros.
  const files = [...sources.keys()].sort().map((name, index) => ({name, index}));
  const groups = Map.groupBy(files, file => path.posix.dirname(file.name));
  const jobs = [...groups].map(([name, files]) => ({
    name, files, size: files.reduce((total, file) => total + sources.get(file.name).length, 0),
  })).sort((a, b) => a.size - b.size);
  // Budget the observed peak of the entire preceding bootstrap (including
  // concurrent target builds) for each worker. Never start more than one per CPU.
  const peak = process.resourceUsage().maxRSS * 1024;
  const count = Math.max(1, Math.min(jobs.length, availableParallelism(), Math.floor(process.availableMemory() / peak)));
  const directory = await mkdtemp(path.join(tmpdir(), 'mirimacs-libraries-'));
  const archive = path.join(directory, 'lisp.tar');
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
  async function compile() {
    while (jobs.length) {
      const job = jobs.pop();
      console.log('Compiling', job.files.length, 'Elisp libraries in', job.name);
      // Compile-time dependencies such as org-persist create temporary
      // directories. The browser checkpoint owns a private Wasm filesystem.
      // The Node editor would need access to the build machine's files.
      await run({checkpoint: checkpoints.get('browser'), ...job});
    }
  }
  try {
    await writeLibraries(archive, sources);
    console.log('Compiling', files.length, 'Elisp libraries with', count, 'workers');
    await Promise.all(Array.from({length: count}, compile));
    const images = new Map();
    for (const [target, checkpoint] of checkpoints) {
      console.log('Installing Elisp libraries for', target);
      images.set(target, await run({checkpoint, target, files, dataRoot, data}));
    }
    await copyFile(archive, path.join(site, 'lisp.tar'));
    return images;
  } finally {
    jobs.length = 0;
    await Promise.allSettled([...active].map(worker => worker.terminate()));
    await rm(directory, {recursive: true, force: true});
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
      await stage('library-literals');
      await stage('compile-library');
    }
    for (const {name, index} of files) {
      const bundle = path.join(directory, index + '.wasm');
      if (target) {
        vm.mountFile('/mirimacs/library.wasm', await readFile(bundle));
        await stage('install-library', name);
      } else {
        vm.mountFile('/mirimacs/library', Buffer.from(name + '\n'));
        await stage('emit-library', name);
        await writeFile(bundle, await vm.readFile('/mirimacs/library.wasm'), {flag: 'wx'});
      }
    }
    if (!target) {
      parentPort.postMessage(files.length);
    } else {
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
      await stage('tests/preload');
      await stage('tests/applications');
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
