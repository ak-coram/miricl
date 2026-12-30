// node scripts/build-mirimacs.mjs [plain miricl.wasm] [site]
import {execFileSync} from 'node:child_process';
import {mkdir, readFile, writeFile} from 'node:fs/promises';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {bundle, extendImageAdapter, loaderSource} from './build-adapter.mjs';
import {loadMiricl} from './miricl-loader.mjs';
import {packageCharsets} from './mirimacs-charsets.mjs';
import {collectAutoloads, packageEshellModules} from './mirimacs-loaddefs.mjs';

const [base = 'miricl.wasm', site = 'build/mirimacs'] = process.argv.slice(2);
const root = path.resolve(import.meta.dirname, '..');
const upstream = path.join(root, 'miriel/upstream');
const revision = 'a360712c9d272d950d8d8255ef74570f7e90b7d9';
const git = (...args) => execFileSync('git', args, {cwd: upstream, encoding: 'utf8'}).trim();
if (git('rev-parse', 'HEAD') !== revision) throw Error('Expected GNU Emacs 31.1 in miriel/upstream.');
git('diff', '--quiet', 'HEAD', '--', 'lisp', 'COPYING', 'admin/charsets', 'admin/unidata');
const catalog = git('ls-files', '-z', '--', 'lisp/*.el').split('\0').filter(Boolean)
  .map(file => file.slice('lisp/'.length));

const read = file => readFile(path.join(root, file));
const write = (name, data) => writeFile(path.join(site, name), data);
const lines = names => Buffer.from([...names].join('\n') + '\n');
const autoloadInputs = new Set(), autoloadOutputs = new Set();
const notices = ['GNU Emacs 31.1 (https://git.savannah.gnu.org/git/emacs.git, ' + revision + ')'];
notices.push('The corresponding sources and copyright notices are under lisp/.');
notices.push(await readFile(path.join(upstream, 'COPYING'), 'utf8'));

async function build(target) {
  const start = performance.now();
  // Select the final host before compiling. Never attach a project directory
  // to the build VM. It only has access to the packaged library catalog.
  const options = {imports: editorImports(), processDirectory: false, onOutput: text => process.stdout.write(text)};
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
      'mirimacs/cua.el', 'mirimacs/highlight.el',
      ...(target === 'node' ? ['mirimacs/command-line.el'] : []),
    ]) vm.mountFile('/' + file, await read(file));
    await stage('build');
    await stage('compile');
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
        await write('lisp/' + name, await vm.readFile('/mirimacs/' + name));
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
// The copies also supply the exact Lisp sources used to build the images.
for (const directory of new Set(catalog.map(name => path.dirname(name))))
  await mkdir(path.join(site, 'lisp', directory), {recursive: true});
for (const name of catalog) {
  const bytes = await readFile(path.join(upstream, 'lisp', name));
  collectAutoloads(autoloadInputs, autoloadOutputs, name, bytes);
  await write('lisp/' + name, bytes);
}
console.log('Packaged', catalog.length, 'GNU Emacs Lisp sources');
const {count, generated} = await packageCharsets(upstream, site);
generated.push(await packageEshellModules(site, catalog));
for (const name of autoloadOutputs) {
  if (catalog.includes(name) || generated.includes(name)) throw Error('Duplicate Lisp library ' + name);
}
catalog.push(...generated);
console.log('Packaged', count, 'charset maps and', generated.length, 'generated Lisp libraries');
for (const name of ['index.html', 'style.css', 'browser.mjs', 'worker.mjs', 'display.mjs', 'canvas.mjs', 'host.mjs', 'terminal.mjs'])
  await write(name, await read('mirimacs/' + name));
await write('node.mjs', await read('scripts/npm-bin.mjs'));
await write('npm-run.mjs', await read('mirimacs/node.mjs'));
await write('miricl-loader.mjs', await loaderSource());
await write('node-files.mjs', await bundle('../mirimacs/node-files.mjs', {node: true}));
await write('LICENSE', await read('LICENSE'));
await write('DEPENDENCY-LICENSES.txt', notices.join('\n\n'));
const {editorImports} = await import(pathToFileURL(path.resolve(site, 'host.mjs')));
for (const target of ['node', 'browser']) await build(target);
