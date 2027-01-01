// node scripts/build-miriel.mjs [plain miricl.wasm] [site directory] [--wasi]
import {readFile, writeFile, mkdir} from 'node:fs/promises';
import {execFileSync} from 'node:child_process';
import path from 'node:path';
import {extendImageAdapter, loaderSource} from './build-adapter.mjs';
import {loadMiricl} from './miricl-loader.mjs';

const root = path.resolve(import.meta.dirname, '..');
const app = path.join(root, 'miriel');
const upstream = path.join(app, 'upstream');
const revision = 'a360712c9d272d950d8d8255ef74570f7e90b7d9';
const inputs = ['lisp/subr.el', ...['cl-lib', 'macroexp', 'cl-extra', 'cl-macs', 'cl-seq',
  'cl-preloaded', 'eieio-core', 'pcase', 'seq', 'map']
  .map(name => 'lisp/emacs-lisp/' + name + '.el')];
const [base = 'miricl.wasm', site = 'build/miriel/site', option] = process.argv.slice(2);
if (option !== undefined && option !== '--wasi') throw Error('Expected --wasi.');
const wasi = option === '--wasi';
const git = (...args) => execFileSync('git', args, {cwd: upstream, encoding: 'utf8'}).trim();
if (git('rev-parse', 'HEAD') !== revision) throw Error('Expected GNU Emacs 31.1 in miriel/upstream.');
git('diff', '--quiet', 'HEAD', '--', ...inputs, 'COPYING');
const vm = await loadMiricl(base, {target: wasi ? 'wasi' : 'portable'});
try {
  if (vm.evaluateClojure || vm.evaluateElisp) throw Error('Build miriel from a plain miricl image.');
  const platform = wasi ? ['wasi-repl.lisp'] : ['interop.lisp', 'session.lisp', 'interop.el'];
  vm.mountFile('/compatibility/utf8.lisp', await readFile(path.join(root, 'compatibility/utf8.lisp')));
  for (const file of ['packages.lisp', 'reader.lisp', 'runtime.lisp', 'numbers.lisp', 'builder.lisp', 'lower.lisp',
    'cl-seq.lisp', 'cl-lib.lisp', 'library-loader.lisp', 'eieio.lisp', 'struct.lisp', 'result-types.lisp', 'terminal.lisp',
    'coding.lisp', 'ccl.lisp', 'json.lisp', 'json-reader.lisp',
    'char-table.lisp', 'case-table.lisp', 'category.lisp', 'syntax.lisp', 'regexp.lisp',
    'completion.lisp', 'threads.lisp', 'process.lisp', 'pipe.lisp', 'time.lisp', ...platform,
    'target.el', 'boot.el', 'cl-generic.el', 'struct.el', 'eieio.el',
    ...inputs.map(name => 'upstream/' + name)])
    vm.mountFile('/miriel/' + file, await readFile(path.join(app, file)));
  const driver = await readFile(path.join(app, 'build.lisp'), 'utf8');
  await vm.evaluateAsync(driver, {source: '/miriel/build.lisp', eof: true});
  await mkdir(site, {recursive: true});
  if (wasi) {
    const libraries = await readFile(path.join(app, 'compile-wasi.lisp'), 'utf8');
    await vm.evaluateAsync(libraries, {source: '/miriel/compile-wasi.lisp', eof: true});
    const output = path.join(site, '../frontend-wasi.wasm');
    await writeFile(output, await vm.readFile('/miriel/frontend.wasm'));
    console.log('Built', output);
  } else {
    const snapshot = await readFile(path.join(app, 'snapshot.lisp'), 'utf8');
    await vm.evaluateAsync(snapshot, {source: '/miriel/snapshot.lisp', eof: true});
    const image = await extendImageAdapter(vm.saveImage(), '../miriel/session.mjs');
    if (!WebAssembly.validate(image)) throw Error('Invalid miriel image.');
    const notices = ['GNU Emacs 31.1 (https://git.savannah.gnu.org/git/emacs.git, ' + revision + ')'];
    for (const file of inputs) {
      const source = await readFile(path.join(upstream, file), 'utf8');
      notices.push(file + '\n' + source.slice(0, source.indexOf(';;; Commentary:')).trim());
    }
    notices.push(await readFile(path.join(upstream, 'COPYING'), 'utf8'));
    await writeFile(path.join(site, 'miriel.wasm'), image);
    await writeFile(path.join(site, 'miricl-loader.mjs'), await loaderSource());
    await writeFile(path.join(site, 'DEPENDENCY-LICENSES.txt'), notices.join('\n\n'));
    await writeFile(path.join(site, 'LICENSE'), await readFile(path.join(root, 'LICENSE')));
    console.log('Built', path.join(site, 'miriel.wasm'), image.length, 'bytes');
  }
} finally {vm.close();}
