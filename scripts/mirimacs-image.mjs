// Prepare one detached editor checkpoint per target, before library installation.
import {createHash} from 'node:crypto';
import {readFile} from 'node:fs/promises';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {parentPort, workerData} from 'node:worker_threads';
import {extendImageAdapter} from './build-adapter.mjs';
import {elispServer} from './build-miriel-editor.mjs';
import {loadMiricl} from './miricl-loader.mjs';

const {base, site, target, parallel, dictionaries, grammars, outputs, dataRoot, data, globals,
  sources, catalog, autoloadInputs, autoloadOutputs} = workerData;
const root = path.resolve(import.meta.dirname, '..');
const upstream = path.join(root, 'miriel/upstream');
const read = file => readFile(path.join(root, file));
const lines = names => Buffer.from([...names].join('\n') + '\n');

// Unicode extends the initial catalog. The other Node outputs already have
// names, so their consumers can wait at the first read, even during preload.
// With one CPU the browser starts with the completed Node catalog and bytes.
const pending = {}, incoming = new Map();
if (target === 'browser' && parallel) {
  for (const [batch, names] of Object.entries(outputs.node)) {
    pending[batch] = Promise.withResolvers();
    for (const name of names ?? []) incoming.set(name, pending[batch].promise);
  }
  parentPort.on('messageerror', error => {throw error;});
  parentPort.on('message', ({batch, files}) => {
    for (const [name, bytes] of files) sources.set(name, bytes);
    if (batch === 'unicode') catalog.push(...files.keys());
    pending[batch].resolve();
  });
}

function publish(batch, names = outputs[target][batch]) {
  const files = new Map(names.map(name => [name, sources.get(name)]));
  parentPort.postMessage({batch, files});
}

async function build() {
  // Select the final host before compiling. Never attach a project directory
  // to the build VM. It only has access to the packaged library catalog.
  const source = async name => {
    if (incoming.has(name)) await incoming.get(name);
    if (!sources.has(name)) throw Error('Missing library ' + name);
    return decodeSource(sources.get(name), name);
  };
  const {editorImports, decodeSource} = await import(pathToFileURL(path.resolve(site, 'host.mjs')));
  const options = {imports: editorImports({source}), processDirectory: false,
    onOutput: text => process.stdout.write('[' + target + '] ' + text)};
  // A user module links to this target's compiler, runtime and editor.
  // Compute its cache namespace once, before shipping the startup image.
  const runtime = await readFile(base);
  const abi = createHash('sha256').update(target).update(runtime);
  let vm = await loadMiricl(runtime, {target, ...options});
  let phase = 'mount';
  async function stage(name) {
    phase = name;
    const source = '/mirimacs/' + name + '.lisp';
    await vm.evaluateAsync((await read(source)).toString('utf8'), {source, eof: true});
  }
  try {
    if (vm.evaluateClojure || vm.evaluateElisp) throw Error('Build mirimacs from plain miricl.');
    for (const kind of ['swank', 'slynk', 'lsp']) {
      const file = 'miricl-' + kind + '.wasm';
      const bytes = await readFile(path.join(path.dirname(base), file));
      abi.update(file).update(bytes);
      vm.mountFile('/' + file, bytes);
    }
    const lsp = [...elispServer, 'mirimacs/lsp.lisp'];
    vm.mountFile('/mirimacs/lsp-sources', lines(lsp));
    for (const file of [
      ...['packages', 'reader', 'runtime', 'numbers', 'builder', 'lower', 'cl-seq', 'cl-lib', 'library-loader',
        'eieio', 'struct', 'result-types', 'terminal', 'coding', 'ccl', 'json', 'json-reader', 'char-table', 'case-table',
        'category', 'syntax', 'regexp', 'completion', 'threads',
        'process', 'pipe', 'interop', 'time', 'session'].map(name => 'miriel/' + name + '.lisp'),
      'compatibility/utf8.lisp',
      ...lsp,
      'mirimacs/inferior-lisp.lisp',
      ...['buffer', 'properties', 'overlay', 'characters', 'charset-map', 'keymap', 'regexp', 'threads', 'motion', 'syntax', 'parse',
        'comments', 'scan', 'platform', 'window', 'configuration', 'bidi', 'elw', 'files', 'process', 'pipe',
        'evaluation', 'faces', 'commands']
        .map(name => 'mirimacs/' + name + '.lisp'),
      'miriel/target.el', 'miriel/interop.el', 'miriel/cl-generic.el', 'miriel/eieio.el',
      'mirimacs/editor.el',
      'mirimacs/graphical.el',
      'mirimacs/web.el',
      'mirimacs/web-search.el',
      'mirimacs/web-input.el',
      'mirimacs/eglot.el',
      'mirimacs/inferior-lisp.el',
      'mirimacs/sessions.el',
      'mirimacs/cua.el',
      ...(target === 'node' ? ['mirimacs/command-line.el', 'mirimacs/servers.lisp'] : []),
    ]) {
      const bytes = await read(file);
      abi.update(file).update(bytes);
      vm.mountFile('/' + file, bytes);
    }
    await stage('build-unit');
    await stage('build');
    if (target === 'node') {
      // The first loadup already needs the case tables. Expand the table
      // macros in Miriel once, then discard the build-only definitions.
      const checkpoint = vm.saveImage();
      vm.mountFile('/mirimacs/unicode.el', await read('mirimacs/unicode.el'));
      for (const name of ['unidata-gen.el', 'UnicodeData.txt', 'SpecialCasing.txt', 'BidiBrackets.txt',
        'BidiMirroring.txt', 'PropertyValueAliases.txt', 'Scripts.txt', 'ScriptExtensions.txt',
        'IdnaMappingTable.txt', 'confusables.txt']) {
        const file = 'admin/unidata/' + name;
        vm.mountFile('/mirimacs/' + file, await readFile(path.join(upstream, file)));
      }
      await stage('unicode');
      const unicode = [];
      const files = Buffer.from(await vm.readFile('/mirimacs/unicode-files')).toString('utf8');
      for (const file of files.trimEnd().split('\n')) {
        const name = 'international/' + file;
        if (catalog.includes(name) || autoloadOutputs.has(name)) throw Error('Duplicate Lisp library ' + name);
        sources.set(name, await vm.readFile('/mirimacs/' + file));
        catalog.push(name);
        unicode.push(name);
      }
      publish('unicode', unicode);
      vm.close();
      vm = await loadMiricl(checkpoint, options);
    }
    vm.mountFile('/mirimacs/elw-abi', Buffer.from(abi.digest('hex')));
    await stage('compile');
    await stage('build-lsp');
    for (const [file, bytes] of data) vm.mountFile(dataRoot + file, bytes);
    vm.mountFile('/mirimacs/data', lines(data.keys()));
    vm.mountFile('/mirimacs/globals', lines(globals));
    await pending.unicode?.promise;
    vm.mountFile('/mirimacs/libraries', lines(catalog));
    await stage('bootstrap');
    await stage('preload');
    if (target === 'node') {
      // Run GNU's dictionary converters once. Restore the editor before
      // registering the new packages, keeping converter state out of both
      // images. Compile the generated Quail libraries with the rest of the archive.
      const checkpoint = vm.saveImage();
      vm.mountFile('/mirimacs/dictionaries.el', await read('mirimacs/dictionaries.el'));
      vm.mountFile('/mirimacs/dictionaries', lines(dictionaries.flat()));
      for (const [file] of dictionaries)
        vm.mountFile('/mirimacs/' + file, await read('miriel/upstream/leim/' + file));
      await stage('dictionaries');
      for (const [, file] of dictionaries)
        sources.set('leim/quail/' + file, await vm.readFile('/mirimacs/' + file));
      vm.close();
      vm = await loadMiricl(checkpoint, options);
      vm.mountFile('/mirimacs/leim-ext.el', await read('miriel/upstream/leim/leim-ext.el'));
      await stage('leim');
      sources.set('leim/leim-list.el', await vm.readFile('/mirimacs/leim-list.el'));
      publish('leim');
    }
    vm.mountFile('/mirimacs/libraries', lines([...autoloadOutputs, ...outputs.browser.indexes]));
    await stage('applications');
    phase = 'save';
    const image = await extendImageAdapter(vm.saveImage(), '../miriel/session.mjs');
    if (!WebAssembly.validate(image)) throw Error('Invalid mirimacs image.');
    // Generate the shared sources in a disposable restore. Keep the
    // checkpoint free of generator bindings and temporary buffers.
    phase = 'restore';
    vm.close();
    vm = await loadMiricl(image, options);
    if (target === 'node') {
      vm.mountFile('/mirimacs/admin/unidata/emoji-test.txt',
        await read('miriel/upstream/admin/unidata/emoji-test.txt'));
      await stage('emoji-labels');
      sources.set('international/emoji-labels.el', await vm.readFile('/mirimacs/emoji-labels.el'));
      vm.mountFile('/mirimacs/autoload-inputs', lines(autoloadInputs));
      vm.mountFile('/mirimacs/autoload-outputs', lines(autoloadOutputs));
      await stage('loaddefs');
      for (const name of autoloadOutputs)
        sources.set(name, await vm.readFile('/mirimacs/' + name));
      publish('loaddefs');
      console.log('Generated', autoloadOutputs.size, 'package autoload libraries');
    } else {
      // CEDET needs the autoloads generated on Node. Run its generators
      // once in the restored browser VM, whose writes stay in memory.
      await pending.loaddefs?.promise;
      vm.mountFile('/mirimacs/grammars', lines(grammars.flat()));
      for (const [file] of grammars)
        vm.mountFile('/mirimacs/admin/grammars/' + file, await read('miriel/upstream/admin/grammars/' + file));
      await stage('grammars');
      for (const [, file] of grammars)
        sources.set('cedet/' + file, await vm.readFile('/mirimacs/cedet/' + file));
      publish('grammars');
      // Scan the complete corpus, including the generated parsers. Custom
      // needs the original preload history without the grammar generators.
      vm.close();
      vm = await loadMiricl(image, options);
      await stage('indexes');
      for (const name of outputs.browser.indexes)
        sources.set(name, await vm.readFile('/mirimacs/' + name));
      publish('indexes');
    }
    return image;
  } catch (error) {
    throw Error(phase + ': ' + (error.diagnostic?.text ?? error.message ?? error));
  } finally {vm.close();}
}

try {
  const image = await build();
  parentPort.postMessage({image}, [image.buffer]);
} finally {parentPort.close();}
