// node scripts/build-editor.mjs swank|slynk|nrepl|lsp|clj-lsp [image] [output] [asdf]
// Mount a verified build copy. The guest driver compiles and combines the units.
import {execFileSync} from 'node:child_process';
import fs from 'node:fs';
import {tmpdir} from 'node:os';
import path from 'node:path';
import {fileURLToPath} from 'node:url';
import {loadMiricl} from './miricl-loader.mjs';
import {renderMetaSpec} from './build-metaspec.mjs';
import {kondoSources} from '../editor/lsp/kondo/sources.mjs';

const root = fileURLToPath(new URL('../', import.meta.url));
const pins = {
  swank: {client: 'slime', revision: '475d28a154aae6d9d2f7d0f04208c5c87b9186ee', version: '2.32.git'},
  slynk: {client: 'sly', revision: '70350623eecd1f41837c9e57cbb6d5c06678a60d', version: '1.0.43'},
};

const documentation = 'compatibility/ide-services/documentation.lisp';

// Keep the build order identical until the frontend starts introducing
// backend-specific packages, macro expansions and generated symbols.
export function editorDependencies(kind) {
  const clojure = kind === 'nrepl' || kind === 'clj-lsp';
  return {
    utf8: 'compatibility/utf8.lisp',
    ...clojure ? {definition_info: 'miriclj/definition-info.lisp'} : {documentation},
    ...kind === 'nrepl' || Object.hasOwn(pins, kind) ? {
      nicknames: 'compatibility/package-local-nicknames.lisp',
      gray: 'compatibility/gray-streams/miricl-gray.lisp',
    } : {},
    ...Object.hasOwn(pins, kind) ? {
      ide_mop: 'compatibility/ide-backends/mop.lisp',
      envelope: 'editor/envelope.lisp',
      objects: 'compatibility/ide-services/objects.lisp',
      transport: 'editor/transport.lisp',
      instrumentation: 'compatibility/ide-services/instrumentation.lisp',
      compilation: 'compatibility/ide-services/compilation.lisp',
      reference_index: 'compatibility/ide-services/reference-index.lisp',
    } : {},
  };
}

const kondoManifest = 'editor/lsp/kondo/sources.txt';

export function manifest(kind) {
  const units = Object.values(editorDependencies(kind));
  if (kind === 'lsp' || kind === 'clj-lsp') {
    const source = name => 'editor/lsp/' + name + '.lisp';
    return [...units, source('documents'), source('syntax'),
      source(kind === 'lsp' ? 'common-lisp' : 'clojure'),
      ...kind === 'clj-lsp' ? [source('kondo/cursor'), kondoManifest,
        source('kondo/diagnostics'), source('kondo/analysis'), source('kondo/namespaces')] : [],
      source('queries'), source('protocol'), source('transport')];
  }
  const clojure = kind === 'nrepl';
  if (!clojure && !Object.hasOwn(pins, kind))
    throw new Error('Specify an editor library (swank, slynk, nrepl, lsp or clj-lsp).');
  const file = clojure ? 'miriclj/nrepl/manifest.txt' : `editor/${kind}.txt`;
  const files = fs.readFileSync(path.join(root, file), 'utf8').trim().split(/\r?\n/u);
  for (const name of files) {
    if (!/^(?:[\w-]+\/)*[\w-]+\.lisp$/u.test(name))
      throw new Error(`Invalid editor source in ${file}: ${name}`);
    units.push(clojure ? 'miriclj/nrepl/' + name : name);
  }
  if (new Set(units).size !== units.length) throw new Error(`Duplicate editor source in ${file}.`);
  return units;
}

function copyClient(kind, files, work) {
  const {client, revision, version} = pins[kind];
  const prefix = 'vendor/' + client + '/';
  const upstream = path.join(root, prefix);
  const git = (...args) => execFileSync('git', ['-C', upstream, ...args], {encoding: 'utf8'});
  const paths = files.filter(name => name.startsWith(prefix)).map(name => name.slice(prefix.length));
  const versionFile = client + '.el';
  if (git('rev-parse', 'HEAD').trim() !== revision)
    throw new Error(`Expected ${prefix} at ${revision}.`);
  git('ls-files', '--error-unmatch', '--', ...paths, versionFile);
  git('diff', '--quiet', 'HEAD', '--', ...paths, versionFile);
  const header = fs.readFileSync(path.join(upstream, versionFile), 'utf8');
  if (header.match(/^;; Version: (.+)$/mu)?.[1] !== version)
    throw new Error(`Unexpected ${client} wire protocol version.`);
  const copy = path.join(work, prefix);
  for (const name of paths) {
    const target = path.join(copy, name);
    fs.mkdirSync(path.dirname(target), {recursive: true});
    fs.copyFileSync(path.join(upstream, name), target);
  }
  const patches = path.join(root, 'patches', kind);
  for (const name of fs.readdirSync(patches).filter(name => name.endsWith('.patch')).sort())
    execFileSync('git', ['apply', '--whitespace=error-all', path.join(patches, name)], {cwd: copy});
  return version;
}

export function editorSources(kind) {
  const files = manifest(kind);
  const work = fs.mkdtempSync(path.join(tmpdir(), 'miricl-editor-'));
  try {
    const sources = new Map();
    if (Object.hasOwn(pins, kind))
      sources.set('/editor/version.txt', Buffer.from(copyClient(kind, files, work)));
    const names = [`miricl-${kind}-build`];
    for (const file of files) {
      const source = path.join(file.startsWith('vendor/') ? work : root, file);
      const target = '/' + file.replace(/^miriclj\/nrepl\//u, 'editor/nrepl/');
      if (file === kondoManifest) {
        const clj = kondoSources(work);
        for (const [name, bytes] of clj) sources.set(name, bytes);
        sources.set(target, Buffer.from([...clj.keys()].join('\n') + '\n'));
        sources.set('/miriclj/load-core.lisp', fs.readFileSync(path.join(root, 'miriclj/load-core.lisp')));
      } else sources.set(target, fs.readFileSync(source));
      names.push(target);
    }
    sources.set('/editor/manifest.txt', Buffer.from(names.join('\n') + '\n'));
    return sources;
  } finally {
    fs.rmSync(work, {recursive: true, force: true});
  }
}

export async function buildEditor(kind, image, output, asdf = path.join(root, 'miricl-asdf.wasm')) {
  const sources = editorSources(kind);
  const clojure = kind === 'nrepl' || kind === 'clj-lsp';
  image ??= path.join(root, clojure ? 'build/miriclj/miriclj-image.wasm' : 'miricl.wasm');
  output = path.resolve(output ?? path.join(root, (clojure ? 'miriclj-' : 'miricl-') +
    kind.replace(/^clj-/, '') + '.wasm'));
  const directory = path.dirname(output);
  const vendor = path.join(root, 'vendor');
  let parent = directory;
  while (!fs.existsSync(parent)) parent = path.dirname(parent);
  const real = fs.realpathSync(parent);
  if (real === vendor || real.startsWith(vendor + path.sep))
    throw new Error('The library output must be outside vendor/.');
  if (sources.has('/' + documentation)) {
    sources.set('/editor/documentation.data', await renderMetaSpec());
    const check = '/editor/check-documentation.lisp';
    sources.set(check, fs.readFileSync(path.join(root, check)));
  }
  const vm = await loadMiricl(image, {onOutput: text => process.stdout.write(text)});
  try {
    for (const [file, bytes] of sources) vm.mountFile(file, bytes);
    vm.mountFile('/editor/asdf.wasm', fs.readFileSync(asdf));
    const driver = fs.readFileSync(path.join(root, 'editor/build.lisp'), 'utf8');
    // Progress is streamed on suspension. The final validation messages
    // can remain in the result after the last suspension.
    const {output: messages} = await vm.evaluateAsync(driver, {source: '/editor/build.lisp', eof: true});
    if (messages) process.stdout.write(messages);
    const bytes = await vm.readFile('/editor/library.wasm');
    if (!WebAssembly.validate(bytes)) throw new Error('Invalid editor Wasm library.');
    fs.mkdirSync(directory, {recursive: true});
    const temporary = fs.mkdtempSync(path.join(directory, '.editor-'));
    try {
      const file = path.join(temporary, 'library.wasm');
      fs.writeFileSync(file, bytes);
      fs.renameSync(file, output);
    } finally { fs.rmSync(temporary, {recursive: true, force: true}); }
    console.log(`Wrote ${output} (${bytes.length} bytes)`);
    return output;
  } finally { vm.close(); }
}

if (process.argv[1] && path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  try {
    await buildEditor(...process.argv.slice(2));
  } catch (error) {
    if (error.output) console.error(error.output);
    console.error(`Editor library build failed: ${error.message}`);
    if (error.backtrace) console.error(error.backtrace);
    process.exitCode = 1;
  }
}
