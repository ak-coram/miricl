// node scripts/build-mirimacs.mjs [plain miricl.wasm] [site]
import {execFileSync} from 'node:child_process';
import {mkdir, readFile, writeFile} from 'node:fs/promises';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {bundle, extendImageAdapter, loaderSource} from './build-adapter.mjs';
import {loadMiricl} from './miricl-loader.mjs';
import {packageCharsets} from './mirimacs-charsets.mjs';
import {writeLibraries} from './mirimacs-archive.mjs';
import {collectAutoloads, packageEshellModules} from './mirimacs-loaddefs.mjs';

const [base = 'miricl.wasm', site = 'build/mirimacs'] = process.argv.slice(2);
const root = path.resolve(import.meta.dirname, '..');
const upstream = path.join(root, 'miriel/upstream');
const revision = 'a360712c9d272d950d8d8255ef74570f7e90b7d9';
const git = (...args) => execFileSync('git', args, {cwd: upstream, encoding: 'utf8'}).trim();
if (git('rev-parse', 'HEAD') !== revision) throw Error('Expected GNU Emacs 31.1 in miriel/upstream.');
git('diff', '--quiet', 'HEAD', '--', 'lisp', 'etc', 'COPYING', 'admin/charsets', 'admin/unidata');
const catalog = git('ls-files', '-z', '--', 'lisp/*.el').split('\0').filter(Boolean)
  .map(file => file.slice('lisp/'.length));

const read = file => readFile(path.join(root, file));
const write = (name, data) => writeFile(path.join(site, name), data);
const lines = names => Buffer.from([...names].join('\n') + '\n');
const autoloadInputs = new Set(), autoloadOutputs = new Set();
const notices = ['GNU Emacs 31.1 (https://git.savannah.gnu.org/git/emacs.git, ' + revision + ')'];
notices.push('Lisp sources are in lisp.tar. The images contain Emacs data files from etc/.');
notices.push(await readFile(path.join(upstream, 'COPYING'), 'utf8'));

async function build(target) {
  const start = performance.now();
  // Select the final host before compiling. Never attach a project directory
  // to the build VM. It only has access to the packaged library catalog.
  const source = async name => {
    if (!sources.has(name)) throw Error('Missing library ' + name);
    return decodeSource(sources.get(name), name);
  };
  const options = {imports: editorImports({source}), processDirectory: false, onOutput: text => process.stdout.write(text)};
  let vm = await loadMiricl(base, {target, ...options});
  async function stage(name) {
    const source = '/mirimacs/' + name + '.lisp';
    await vm.evaluateAsync((await read(source)).toString('utf8'), {source, eof: true});
  }
  try {
    if (vm.evaluateClojure || vm.evaluateElisp) throw Error('Build mirimacs from plain miricl.');
    for (const file of [
      ...['packages', 'reader', 'runtime', 'numbers', 'builder', 'lower', 'library-loader',
        'eieio', 'struct', 'terminal', 'coding', 'char-table', 'case-table',
        'category', 'syntax', 'regexp', 'completion', 'threads',
        'process', 'pipe', 'interop', 'time', 'session'].map(name => 'miriel/' + name + '.lisp'),
      'compatibility/utf8.lisp',
      ...['buffer', 'properties', 'overlay', 'characters', 'charset-map', 'keymap', 'regexp', 'threads', 'motion', 'syntax', 'parse',
        'comments', 'scan', 'platform', 'window', 'files', 'process', 'pipe',
        'evaluation', 'faces', 'commands']
        .map(name => 'mirimacs/' + name + '.lisp'),
      'miriel/target.el', 'miriel/interop.el', 'mirimacs/editor.el',
      'mirimacs/cua.el',
      ...(target === 'node' ? ['mirimacs/command-line.el'] : []),
    ]) vm.mountFile('/' + file, await read(file));
    await stage('build');
    await stage('compile');
    for (const [file, bytes] of data) vm.mountFile(dataRoot + file, bytes);
    vm.mountFile('/mirimacs/data', lines(data.keys()));
    vm.mountFile('/mirimacs/libraries', lines(catalog));
    await stage('bootstrap');
    vm.mountFile('/mirimacs/BidiBrackets.txt', await read('miriel/upstream/admin/unidata/BidiBrackets.txt'));
    await stage('preload');
    vm.mountFile('/mirimacs/libraries', lines(autoloadOutputs));
    await stage('applications');
    const image = await extendImageAdapter(vm.saveImage(), '../miriel/session.mjs');
    if (!WebAssembly.validate(image)) throw Error('Invalid mirimacs image.');
    // Test a fresh restore. Do not retain test functions or temporary
    // buffers, or override the target saved in the image.
    vm.close();
    vm = await loadMiricl(image, options);
    for (const [file, bytes] of data)
      if (!bytes.equals(await vm.readFile(dataRoot + file))) throw Error('Data mismatch after restore: ' + file);
    await stage('tests/native-entry');
    await stage('tests/preload');
    await stage('tests/applications');
    for (const test of ['languages', 'faces', 'oclosure']) {
      const file = '/mirimacs/tests/' + test + '.el';
      const {value} = await vm.evaluateElisp((await read(file)).toString('utf8'), {file, mode: 'native'});
      if (value !== test + '-ok') throw Error('Failed to restore ' + test);
    }
    // Generate the shared source files once. This verification VM is
    // discarded, so build-only bindings never enter either saved image.
    if (target === 'node') {
      vm.mountFile('/mirimacs/autoload-inputs', lines(autoloadInputs));
      vm.mountFile('/mirimacs/autoload-outputs', lines(autoloadOutputs));
      await stage('loaddefs');
      for (const name of autoloadOutputs)
        sources.set(name, await vm.readFile('/mirimacs/' + name));
      console.log('Generated', autoloadOutputs.size, 'package autoload libraries');
    }
    const filename = 'mirimacs-' + target + '.wasm';
    await write(filename, image);
    console.log('Built', filename, image.length, 'bytes in', Math.round(performance.now() - start), 'ms');
  } catch (error) {
    throw Error(error.diagnostic?.text ?? error.message);
  } finally {vm.close();}
}

await mkdir(site, {recursive: true});
// Keep optional libraries byte for byte, outside the startup download.
// Use the very same bytes to build both images and the archive.
const sources = new Map();
for (const name of catalog) {
  const bytes = await readFile(path.join(upstream, 'lisp', name));
  collectAutoloads(autoloadInputs, autoloadOutputs, name, bytes);
  sources.set(name, bytes);
}
console.log('Packaged', catalog.length, 'GNU Emacs Lisp sources');
// Makefile.in install-arch-indep omits change logs and refcard build
// inputs. Generate the installed version file as in etc-emacsver.
const dataRoot = '/.mirimacs/31.1/etc/', data = new Map();
for (const file of git('ls-files', '-z', '--', 'etc/').split('\0').filter(Boolean)) {
  if (path.basename(file).startsWith('ChangeLog')) continue;
  const bytes = await readFile(path.join(upstream, file));
  if (file === 'etc/refcards/emacsver.tex.in')
    data.set('refcards/emacsver.tex', Buffer.from(bytes.toString().replace('@majorversion@', '31')));
  else data.set(file.slice('etc/'.length), bytes);
}
const generated = await packageCharsets(upstream, sources, data);
generated.push(packageEshellModules(sources));
for (const name of autoloadOutputs) {
  if (catalog.includes(name) || generated.includes(name)) throw Error('Duplicate Lisp library ' + name);
}
catalog.push(...generated);
console.log('Packaged', data.size, 'data files and', generated.length, 'generated Lisp libraries');
for (const name of ['index.html', 'style.css', 'browser.mjs', 'worker.mjs', 'display.mjs', 'canvas.mjs', 'host.mjs', 'terminal.mjs'])
  await write(name, await read('mirimacs/' + name));
await write('node.mjs', await read('scripts/npm-bin.mjs'));
await write('npm-run.mjs', await read('mirimacs/node.mjs'));
await write('miricl-loader.mjs', await loaderSource());
await write('node-files.mjs', await bundle('../mirimacs/node-files.mjs', {node: true}));
await write('LICENSE', await read('LICENSE'));
await write('DEPENDENCY-LICENSES.txt', notices.join('\n\n'));
const {editorImports, decodeSource} = await import(pathToFileURL(path.resolve(site, 'host.mjs')));
for (const target of ['node', 'browser']) await build(target);
await writeLibraries(path.join(site, 'lisp.tar'), sources);
