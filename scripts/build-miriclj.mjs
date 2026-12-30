// Bundle the ASDF system's libraries, then compile the guest frontend and core.
import fs from 'node:fs/promises';
import {execFileSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {parseArgs} from 'node:util';
import path from 'node:path';
import {gzipImage} from './image-gzip.mjs';
import {loadMiricl} from './miricl-loader.mjs';
import {collectCompilationStatistics, writeCompilationStatistics} from './compilation-statistics.mjs';
import {initializeMiriclj} from './snapshot-miriclj.mjs';
import {loaderSource} from './build-adapter.mjs';
import {coreAsyncSources} from '../miriclj/ports.mjs';

const root = path.resolve(import.meta.dirname, '..'), app = path.join(root, 'miriclj');
const directory = path.join(root, 'build/miriclj');
const libraryBundle = 'build/miriclj-libraries.wasm';
const {values: options} = parseArgs({options: {
  'reuse-bundle': {type: 'boolean'},
  target: {type: 'string'},
  'direct-linking': {type: 'string', default: 'core'},
  source: {type: 'string', multiple: true, default: []},
}});
const linkingModes = new Map([['off', 'nil'], ['core', ':core'], ['all', 't']]);
const linking = linkingModes.get(options['direct-linking']);
if (!linking) throw new Error('--direct-linking expects off, core or all.');
const workload = {workload: 'miriclj', workloadScope: 'application'};
if (!options['reuse-bundle']) {
  execFileSync(process.execPath, [path.join(root, 'scripts/repl.mjs'), 'miricl-repl.wasm',
    '--directory', '.', '--bundle', 'miriclj', '--output', libraryBundle],
  {cwd: app, stdio: 'inherit'});
}
const output = path.join(directory, 'miriclj.wasm');
const runtime = await fs.readFile(path.join(app, 'miricl.wasm'));
await fs.mkdir(directory, {recursive: true});
const dependencyFile = 'dependencies-native.wasm';

async function prepareDependencies() {
  const [original, recipe] = await Promise.all([
    fs.readFile(path.join(app, libraryBundle)),
    fs.readFile(path.join(app, 'prepare-dependencies.lisp')),
  ]);
  if (options['reuse-bundle'])
    await writeCompilationStatistics({...workload, phase: 'miricl-bundle:dump-system', compilationMode: 'portable',
      status: 'cached', counters: [], reason: 'Reused the ASDF library bundle.'});
  const hash = createHash('sha256');
  for (const bytes of [runtime, original, recipe]) hash.update(createHash('sha256').update(bytes).digest());
  const cache = path.join(directory, 'dependencies', hash.digest('hex'));
  const stage = {...workload, phase: 'compile native dependencies', compilationMode: 'native'};
  let cached;
  try {
    cached = await fs.readFile(path.join(cache, dependencyFile));
  } catch (error) {
    if (error.code !== 'ENOENT') throw error;
  }
  if (cached) {
    await writeCompilationStatistics({...stage, status: 'cached', counters: [],
      reason: 'Reused the native dependency bundle.'});
    return cached;
  }
  const compiler = await loadMiricl(runtime);
  try {
    compiler.mountFile('/dependencies.wasm', original);
    compiler.mountFile('/prepare-dependencies.lisp', recipe);
    await collectCompilationStatistics(compiler, stage,
      () => compiler.evaluateAsync('(progn (setq miricl-compiler:*compile-evaluations* nil) (load "/prepare-dependencies.lisp") (values))', {eof: true}));
    const bytes = await compiler.readFile('/' + dependencyFile);
    await fs.mkdir(path.dirname(cache), {recursive: true});
    const temporary = await fs.mkdtemp(cache + '-');
    try {
      await fs.writeFile(path.join(temporary, dependencyFile), bytes);
      try {await fs.rename(temporary, cache);}
      catch (error) {if (error.code !== 'EEXIST' && error.code !== 'ENOTEMPTY') throw error;}
    } finally {await fs.rm(temporary, {recursive: true, force: true});}
    return bytes;
  } catch (error) {
    console.error(error.message, error.output, error.backtrace);
    throw new Error('Could not prepare the miriclj dependencies.', {cause: error});
  } finally {compiler.close();}
}

async function buildOverlay(dependencies) {
  const compiler = await loadMiricl(runtime, {target: options.target});
  try {
    for (const name of ['packages.lisp', 'data.lisp', 'diagnostics.lisp', 'reader.lisp', 'builder.lisp', 'lower.lisp', 'string.lisp', 'regex.lisp', 'edn.lisp', 'refs.lisp', 'async.lisp', 'macros.lisp',
      'type-runtime.lisp', 'type-frontend.lisp', 'hierarchies.lisp', 'transients.lisp', 'arrays.lisp', 'interop.lisp',
      'io.lisp', 'core-info.lisp', 'core.clj', 'load-core.lisp', 'wasi-repl.lisp', 'build-bundle.lisp', 'miricl-asdf.wasm']) {
      compiler.mountFile('/' + name, await fs.readFile(path.join(app, name)));
    }
    compiler.mountFile('/' + dependencyFile, dependencies);
    const sources = [];
    for (const name of ['test', 'threads', 'zip']) {
      const guest = '/miriclj/' + name + '.clj';
      compiler.mountFile(guest, await fs.readFile(path.join(app, name + '.clj')));
      sources.push('"' + guest + '"');
    }
    for (const [guest, source] of await coreAsyncSources()) {
      compiler.mountFile(guest, source);
      sources.push('"' + guest + '"');
    }
    for (const [index, file] of options.source.entries()) {
      const guest = `/sources/${index}/${path.basename(file)}`;
      compiler.mountFile(guest, await fs.readFile(file));
      sources.push('"' + guest.replace(/["\\]/gu, '\\$&') + '"');
    }
    compiler.mountFile('/build-options.sexp', `(${linking} ${sources.join(' ')})`);
    await collectCompilationStatistics(compiler, {...workload, compilationMode: 'mixed',
      phase: 'compile frontend, core, packaged libraries and terminal'},
      () => compiler.evaluateAsync('(progn (setq miricl-compiler:*compile-evaluations* nil) (load "/build-bundle.lisp"))', {eof: true}));
    await fs.writeFile(output, await compiler.readFile('/miriclj.wasm'));
  } catch (error) {
    console.error(error.message, error.output, error.backtrace);
    throw new Error('Could not build miriclj.wasm.', {cause: error});
  } finally {compiler.close();}
}
await buildOverlay(await prepareDependencies());
const imageName = 'miriclj-image.wasm.gz';
const image = await initializeMiriclj(runtime, await fs.readFile(output), options.target);
const site = await fs.mkdtemp(path.join(directory, 'site-'));
await Promise.all([
  fs.writeFile(path.join(directory, 'miriclj-image.wasm'), image),
  loaderSource().then(code => fs.writeFile(path.join(site, 'miricl-loader.mjs'), code)),
  fs.copyFile(path.join(root, 'LICENSE'), path.join(site, 'LICENSE')),
  fs.writeFile(path.join(site, imageName), gzipImage(image)),
]);
const dependencies = await fs.readdir(path.join(app, 'quicklisp'));
// These notices also ship with the CLI.
const notices = [
  'core.async (ported for miriclj)\nCopyright (c) Rich Hickey and contributors. All rights reserved.',
  await fs.readFile(path.join(root, 'vendor/core.async/LICENSE'), 'utf8'),
];
for (const name of dependencies.sort()) {
  const dir = path.join(app, 'quicklisp', name);
  const files = await fs.readdir(dir);
  const licenses = files.filter(file => /^(?:licen[cs]e|copying|copyright)(?:\.|$)/iu.test(file));
  if (!licenses.length) licenses.push(...files.filter(file => /^readme(?:\.|$)/iu.test(file)));
  if (!licenses.length) throw new Error(`Missing license or README for ${name}.`);
  notices.push(name, ...await Promise.all(licenses.map(file => fs.readFile(path.join(dir, file), 'utf8'))));
  if (name === 'cl-ppcre') {
    // The character-set implementation carries an additional BSD notice.
    const charset = await fs.readFile(path.join(dir, 'charset.lisp'), 'utf8');
    const header = charset.match(/^;;; Copyright[^]*?(?=^\()/mu);
    if (!header) throw new Error('Missing CL-PPCRE charset.lisp notice.');
    notices.push('cl-ppcre/charset.lisp', header[0].replace(/^;;; ?/gmu, '').trim());
  }
}
await fs.writeFile(path.join(site, 'DEPENDENCY-LICENSES.txt'), notices.join('\n\n'));
const destination = path.join(directory, 'site');
await fs.rm(destination, {recursive: true, force: true});
await fs.rename(site, destination);
console.log(`Built ${output} and ${destination}.`);
