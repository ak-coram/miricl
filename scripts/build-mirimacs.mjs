// node scripts/build-mirimacs.mjs [plain miricl.wasm] [site]
import {execFileSync} from 'node:child_process';
import {mkdir, readFile, writeFile} from 'node:fs/promises';
import {availableParallelism} from 'node:os';
import path from 'node:path';
import {serialize} from 'node:v8';
import {Worker} from 'node:worker_threads';
import {writeDisplays} from './mirimacs-display.mjs';
import {writeLibraries} from './mirimacs-archive.mjs';
import {packageCharsets} from './mirimacs-charsets.mjs';
import {packageDoc} from './mirimacs-doc.mjs';
import {buildLibraries} from './mirimacs-libraries.mjs';
import {collectAutoloads, packageEshellModules} from './mirimacs-loaddefs.mjs';

const [base = 'miricl.wasm', site = 'build/mirimacs', staging] = process.argv.slice(2);
const component = await readFile(path.join(path.dirname(base), 'miricl-repl.wasm'));
const root = path.resolve(import.meta.dirname, '..');
const upstream = path.join(root, 'miriel/upstream');
const revision = 'a360712c9d272d950d8d8255ef74570f7e90b7d9';
const sesman = path.join(root, 'vendor/sesman');
const sesmanFiles = ['sesman.el', 'sesman-browser.el'];
const dictionaries = [
  ['CXTERM-DIC/Punct.tit', 'Punct.el'], ['CXTERM-DIC/Punct-b5.tit', 'Punct-b5.el'],
  ['CXTERM-DIC/TONEPY.tit', 'TONEPY.el'], ['CXTERM-DIC/PY-b5.tit', 'PY-b5.el'],
  ['MISC-DIC/pinyin.map', 'PY.el'],
];
// Inputs and installed names from admin/grammars/Makefile.in.
const grammars = [
  ['scheme.by', 'semantic/bovine/scm-by.el'], ['make.by', 'semantic/bovine/make-by.el'],
  ['c.by', 'semantic/bovine/c-by.el'], ['grammar.wy', 'semantic/grammar-wy.el'],
  ['srecode-template.wy', 'srecode/srt-wy.el'], ['js.wy', 'semantic/wisent/js-wy.el'],
  ['java-tags.wy', 'semantic/wisent/javat-wy.el'], ['python.wy', 'semantic/wisent/python-wy.el'],
];
const gitIn = (cwd, ...args) => execFileSync('git', args, {cwd, encoding: 'utf8'}).trim();
const git = (...args) => gitIn(upstream, ...args);
if (git('rev-parse', 'HEAD') !== revision) throw Error('Expected GNU Emacs 31.1 in miriel/upstream.');
git('diff', '--quiet', 'HEAD', '--', 'lisp', 'src', 'etc', 'COPYING', 'Makefile.in', 'build-aux/move-if-change',
  'admin/charsets', 'admin/unidata', 'admin/grammars',
  'leim/leim-ext.el', ...dictionaries.map(([file]) => 'leim/' + file));
const catalog = git('ls-files', '-z', '--', 'lisp/*.el').split('\0').filter(Boolean)
  .map(file => file.slice('lisp/'.length));
const sesmanRevision = gitIn(root, 'rev-parse', ':vendor/sesman');
if (gitIn(sesman, 'rev-parse', 'HEAD') !== sesmanRevision)
  throw Error('Expected vendor/sesman at ' + sesmanRevision + '.');
gitIn(sesman, 'ls-files', '--error-unmatch', '--', ...sesmanFiles);
gitIn(sesman, 'diff', '--quiet', 'HEAD', '--', ...sesmanFiles);

const read = file => readFile(path.join(root, file));
const write = (name, data) => writeFile(path.join(site, name), data);
const autoloadInputs = new Set(), autoloadOutputs = new Set();
const notices = ['GNU Emacs 31.1 (https://git.savannah.gnu.org/git/emacs.git, ' + revision + ')'];
notices.push('Lisp sources are in lisp.tar. The images contain Emacs data files from etc/.');
notices.push('The DOC file contains primitive documentation from GNU Emacs src/.');
notices.push('Sesman (https://github.com/vspinu/sesman, ' + sesmanRevision + ')\n' +
  'Copyright (C) 2018, Vitalie Spinu. GPLv3 or later. Sources are in lisp.tar.');
notices.push(await readFile(path.join(upstream, 'COPYING'), 'utf8'));
notices.push((await read('editor/NOTICE')).toString('utf8'));
notices.push('Chinese input methods in lisp.tar retain the CXTERM and CCE notices in leim/quail/.');
notices.push('Generated parsers in lisp.tar retain the Ecma and Python Software Foundation notices in cedet/semantic/wisent/.');
notices.push('Unicode 17.0 character and emoji data (https://www.unicode.org/license.txt)');
notices.push(await readFile(path.join(root, 'mirimacs/UNICODE-LICENSE.txt'), 'utf8'));

await mkdir(site, {recursive: true});
// The compiler and the archive must see the same original source bytes.
const sources = new Map();
for (const name of catalog) {
  const bytes = await readFile(path.join(upstream, 'lisp', name));
  collectAutoloads(autoloadInputs, autoloadOutputs, name, bytes);
  sources.set(name, bytes);
}
console.log('Packaged', catalog.length, 'GNU Emacs Lisp sources');
for (const name of sesmanFiles) {
  if (sources.has(name)) throw Error('Duplicate Lisp library ' + name);
  sources.set(name, await readFile(path.join(sesman, name)));
  catalog.push(name);
}
// Makefile.in install-arch-indep omits change logs and refcard build
// inputs. Generate the installed version file as in etc-emacsver.
const dataRoot = '/.mirimacs/31.1/etc/', data = new Map();
for (const file of git('ls-files', '-z', '--', 'etc/').split('\0').filter(Boolean)) {
  if (path.basename(file).startsWith('ChangeLog') || file === 'etc/refcards/emacsver.tex.in') continue;
  const bytes = await readFile(path.join(upstream, file));
  data.set(file.slice('etc/'.length), bytes);
}
const declarations = new Set(git('ls-files', '-z', '--', 'src/*.c', 'src/*.m').split('\0'));
const {doc, globals} = await packageDoc(upstream, declarations);
data.set('DOC', doc);
const generated = await packageCharsets(upstream, sources, data);
const leim = 'leim/leim-list.el', emoji = 'international/emoji-labels.el';
const quail = dictionaries.map(([, file]) => 'leim/quail/' + file);
const parsers = grammars.map(([, file]) => 'cedet/' + file);
const indexes = ['finder-inf.el', 'cus-load.el'];
generated.push(packageEshellModules(sources), leim, emoji, ...quail, ...parsers);
for (const name of [...autoloadOutputs, ...indexes]) {
  if (catalog.includes(name) || generated.includes(name)) throw Error('Duplicate Lisp library ' + name);
}
catalog.push(...generated);
await writeDisplays(site);
await write('LICENSE', await read('LICENSE'));
await write('DEPENDENCY-LICENSES.txt', notices.join('\n\n'));

// Each target has its own compiler and load history. Forward just the
// generated files, in dependency order. Only Unicode discovers new names.
const outputs = {
  node: {unicode: null, leim: [...quail, leim], loaddefs: [emoji, ...autoloadOutputs]},
  browser: {grammars: parsers, indexes},
};
const parallel = availableParallelism() > 1;
const workers = new Map();
function build(target) {
  return new Promise((resolve, reject) => {
    const start = performance.now();
    const worker = new Worker(new URL('./mirimacs-image.mjs', import.meta.url), {
      workerData: {base, site, target, parallel, dictionaries, grammars, outputs, dataRoot, data, globals,
        sources, catalog, autoloadInputs, autoloadOutputs},
    });
    workers.set(target, worker);
    const expected = Object.keys(outputs[target]);
    let image;
    const fail = error => reject(Error(target + ': ' + error.message, {cause: error}));
    worker.on('error', fail);
    worker.on('messageerror', fail);
    worker.on('message', message => {
      try {
        if (!expected.length && !image && message.image instanceof Uint8Array) {
          image = message.image;
          return;
        }
        const {batch, files} = message;
        if (!batch || batch !== expected.shift()) throw Error('Unexpected library batch ' + batch);
        const names = outputs[target][batch];
        if (!files.size || names && (files.size !== names.length || names.some(name => !files.has(name))))
          throw Error('Incomplete library batch ' + batch);
        for (const [name, bytes] of files) {
          if (sources.has(name)) throw Error('Duplicate Lisp library ' + name);
          if (!(bytes instanceof Uint8Array)) throw Error('Missing library ' + name);
          sources.set(name, bytes);
        }
        if (batch === 'unicode') {
          catalog.push(...files.keys());
          console.log('Packaged', data.size, 'data files and', generated.length + files.size, 'generated Lisp libraries');
        }
        if (target === 'node') workers.get('browser')?.postMessage(message);
      } catch (error) {fail(error);}
    });
    worker.once('exit', code => {
      if (code || !image) return fail(Error('Image worker exited without success (code ' + code + ')'));
      console.log('Prepared', target, 'checkpoint in', Math.round(performance.now() - start), 'ms');
      resolve([target, image]);
    });
  });
}

let checkpoints;
try {
  checkpoints = parallel ? await Promise.all([build('node'), build('browser')])
    : [await build('node'), await build('browser')];
} catch (error) {
  await Promise.allSettled([...workers.values()].map(worker => worker.terminate()));
  throw error;
}
// The themes and their supporting libraries live under data-directory.
// Compile them at their installed paths, keeping their source in the
// images and their directory off load-path, as required by require-theme.
const files = [...sources.keys()].sort().map((name, index) => ({name, index, size: sources.get(name).length}));
for (const [name, bytes] of data) {
  if (name.startsWith('themes/') && name.endsWith('.el'))
    files.push({name: dataRoot + name, index: files.length, size: bytes.length});
}
const inputs = {checkpoints: new Map(checkpoints), files, dataRoot, data, component,
  peak: process.resourceUsage().maxRSS * 1024};
if (staging) {
  await mkdir(staging, {recursive: true});
  await writeLibraries(path.join(site, 'lisp.tar'), sources);
  await writeFile(path.join(staging, 'editors.bin'), serialize(inputs));
} else await buildLibraries(site, inputs, sources);
