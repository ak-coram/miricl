// Bundle the ASDF system's libraries, then compile the guest frontend and core.
import fs from 'node:fs/promises';
import {execFileSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {parseArgs} from 'node:util';
import path from 'node:path';
import {versionAssets} from './version-assets.mjs';
import {gzipSnapshot} from './wasm-size.mjs';
import {loadMiricl} from './miricl-loader.mjs';
import {initializeMiriclj} from './snapshot-miriclj.mjs';
import {loaderSource} from './build-adapter.mjs';
import {chessModule} from './build-repl-modules.mjs';
import {examples} from '../miriclj/examples.mjs';

const root = path.resolve(import.meta.dirname, '..'), app = path.join(root, 'miriclj');
const directory = path.join(root, 'build/miriclj');
const libraryBundle = 'build/miriclj-libraries.wasm';
const {values: options} = parseArgs({options: {
  'reuse-bundle': {type: 'boolean'},
  'direct-linking': {type: 'string', default: 'core'},
  source: {type: 'string', multiple: true, default: []},
}});
const linkingModes = new Map([['off', 'nil'], ['core', ':core'], ['all', 't']]);
const linking = linkingModes.get(options['direct-linking']);
if (!linking) throw new Error('--direct-linking expects off, core or all.');
if (!options['reuse-bundle']) {
  execFileSync(process.execPath, [path.join(root, 'scripts/repl.mjs'), 'miricl-repl.wasm',
    '--directory', '.', '--bundle', 'miriclj', '--output', libraryBundle],
  {cwd: app, stdio: 'inherit'});
}
const output = path.join(directory, 'miriclj.wasm');
const runtime = await fs.readFile(path.join(app, 'miricl.wasm'));
await fs.mkdir(directory, {recursive: true});
const dependencyFiles = ['dependencies-portable.wasm', 'dependencies-native.wasm'];

async function prepareDependencies() {
  const [original, recipe] = await Promise.all([
    fs.readFile(path.join(app, libraryBundle)),
    fs.readFile(path.join(app, 'prepare-dependencies.lisp')),
  ]);
  const hash = createHash('sha256');
  for (const bytes of [runtime, original, recipe]) hash.update(createHash('sha256').update(bytes).digest());
  const cache = path.join(directory, 'dependencies', hash.digest('hex'));
  try {
    return await Promise.all(dependencyFiles.map(name => fs.readFile(path.join(cache, name))));
  } catch (error) {
    if (error.code !== 'ENOENT') throw error;
  }
  const compiler = await loadMiricl(runtime);
  try {
    compiler.mountFile('/dependencies.wasm', original);
    compiler.mountFile('/prepare-dependencies.lisp', recipe);
    await compiler.evaluateAsync('(progn (setq miricl-compiler:*compile-evaluations* nil) (load "/prepare-dependencies.lisp") (values))', {eof: true});
    const outputs = await Promise.all(dependencyFiles.map(name => compiler.readFile('/' + name)));
    await fs.mkdir(path.dirname(cache), {recursive: true});
    const temporary = await fs.mkdtemp(cache + '-');
    try {
      await Promise.all(dependencyFiles.map((name, i) => fs.writeFile(path.join(temporary, name), outputs[i])));
      try {await fs.rename(temporary, cache);}
      catch (error) {if (error.code !== 'EEXIST' && error.code !== 'ENOTEMPTY') throw error;}
    } finally {await fs.rm(temporary, {recursive: true, force: true});}
    return outputs;
  } catch (error) {
    console.error(error.message, error.output, error.backtrace);
    throw new Error('Could not prepare the miriclj dependencies.', {cause: error});
  } finally {compiler.close();}
}

async function buildOverlays(dependencies) {
  const compiler = await loadMiricl(runtime);
  try {
    for (const name of ['packages.lisp', 'data.lisp', 'diagnostics.lisp', 'reader.lisp', 'builder.lisp', 'lower.lisp', 'string.lisp', 'regex.lisp', 'edn.lisp', 'refs.lisp', 'async.lisp', 'macros.lisp',
      'type-runtime.lisp', 'type-frontend.lisp', 'hierarchies.lisp', 'transients.lisp', 'arrays.lisp', 'interop.lisp', 'io.lisp', 'core.clj', 'load-core.lisp', 'build-bundle.lisp', 'miricl-asdf.wasm']) {
      compiler.mountFile('/' + name, await fs.readFile(path.join(app, name)));
    }
    dependencyFiles.forEach((name, i) => compiler.mountFile('/' + name, dependencies[i]));
    const sources = [];
    for (const [index, file] of options.source.entries()) {
      const guest = `/sources/${index}/${path.basename(file)}`;
      compiler.mountFile(guest, await fs.readFile(file));
      sources.push('"' + guest.replace(/["\\]/gu, '\\$&') + '"');
    }
    compiler.mountFile('/build-options.sexp', `(${linking} ${sources.join(' ')})`);
    await compiler.evaluateAsync('(progn (setq miricl-compiler:*compile-evaluations* nil) (load "/build-bundle.lisp"))', {eof: true});
    await fs.writeFile(output, await compiler.readFile('/miriclj.wasm'));
    await fs.writeFile(path.join(directory, 'miriclj-portable.wasm'), await compiler.readFile('/miriclj-portable.wasm'));
  } catch (error) {
    console.error(error.message, error.output, error.backtrace);
    throw new Error('Could not build miriclj.wasm.', {cause: error});
  } finally {compiler.close();}
}
await buildOverlays(await prepareDependencies());
const imageName = 'miriclj-image.wasm.gz';
const image = await initializeMiriclj(runtime, await fs.readFile(output));
const site = await fs.mkdtemp(path.join(directory, 'site-'));
await fs.mkdir(path.join(site, 'examples'));
const local = ['index.html', 'client.mjs', 'examples.mjs', 'worker.mjs',
  ...new Set(examples.map(example => example.file))];
const shared = ['repl-debugger.mjs', 'repl-diagnostics.mjs', 'miricl-loader.mjs',
  'dev-status.mjs', 'repl-development.mjs'];
const worksheet = ['app.mjs', 'session-store.mjs', 'worksheet.css', 'repl-modules.mjs'];
const chess = 'examples/chess.mjs';
await Promise.all([
  chessModule().then(bytes => fs.writeFile(path.join(site, chess), bytes)),
  ...local.map(name => fs.copyFile(path.join(app, name), path.join(site, name))),
  fs.writeFile(path.join(directory, 'miriclj-image.wasm'), image),
  ...shared.map(name => name === 'miricl-loader.mjs'
    ? loaderSource().then(code => fs.writeFile(path.join(site, name), code))
    : fs.copyFile(path.join(root, 'scripts', name), path.join(site, name))),
  ...worksheet.map(name => fs.copyFile(path.join(root, 'app-common', name), path.join(site, name))),
  fs.copyFile(path.join(root, 'LICENSE'), path.join(site, 'LICENSE')),
  fs.writeFile(path.join(site, imageName), gzipSnapshot(image)),
]);
const dependencies = await fs.readdir(path.join(app, 'quicklisp'));
// chess.mjs carries its own license. These notices also ship with the CLI.
const notices = [];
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
const assets = [...local, ...shared, ...worksheet, chess, imageName, 'LICENSE', 'DEPENDENCY-LICENSES.txt'];
const assetVersion = await versionAssets(site, assets);
await fs.writeFile(path.join(site, 'build.json'), JSON.stringify({assetVersion, dependencies, assets}, null, 2) + '\n');
const destination = path.join(directory, 'site');
await fs.rm(destination, {recursive: true, force: true});
await fs.rename(site, destination);
console.log(`Built ${output} and ${destination}.`);
