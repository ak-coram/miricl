// node scripts/build-editor.mjs swank|slynk|lsp [image] [output] [asdf]
// Mount a verified build copy. The guest driver compiles and combines the units.
import {execFileSync} from 'node:child_process';
import fs from 'node:fs';
import {tmpdir} from 'node:os';
import path from 'node:path';
import {fileURLToPath} from 'node:url';
import {loadMiricl} from './miricl-loader.mjs';
import {renderMetaSpec} from './build-metaspec.mjs';

const root = fileURLToPath(new URL('../', import.meta.url));
const pins = {
  swank: {client: 'slime', revision: '0c6c8270bf2a5185f7f208b840313ff26b5e2580', version: '2.32.git'},
  slynk: {client: 'sly', revision: '70350623eecd1f41837c9e57cbb6d5c06678a60d', version: '1.0.43'},
};

const documentation = 'compatibility/ide-services/documentation.lisp';
export const utf8 = 'compatibility/utf8.lisp';
export const streamDependencies = {
  nicknames: 'compatibility/package-local-nicknames.lisp',
  gray: 'compatibility/gray-streams/miricl-gray.lisp',
};

// Keep the build order identical until the frontend starts introducing
// backend-specific packages, macro expansions and generated symbols.
export function editorDependencies(kind) {
  return {
    utf8, documentation, loop: 'compatibility/ide-services/loop.lisp',
    ...Object.hasOwn(pins, kind) ? {
      ...streamDependencies,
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

export const lspEditing = ['editor/lsp/ranges.lisp', 'editor/lsp/indentation.lisp'];
// The Emacs and Common Lisp servers use the same incremental source
// regions, versioned documents and dispatcher. Their scanners and
// source analysis run separately in the host language's own image.
export const lispServer = ['editor/lsp/common-lisp/protocol.lisp',
  'editor/lsp/common-lisp/transport.lisp', 'editor/lsp/sources.lisp'];

export function manifest(kind) {
  const units = Object.values(editorDependencies(kind));
  if (kind === 'lsp') {
    const source = name => 'editor/lsp/common-lisp/' + name + '.lisp';
    const files = ['documents', 'symbols', 'syntax', 'scanner', 'bindings', 'project', 'index',
      'clauses', 'usage', 'types', 'calls', 'classes', 'live-classes', 'structure',
      'class-checks', 'packages', 'analysis', 'diagnostics', 'call-completion', 'object-completion',
      'syntax-completion'];
    return [...units, ...files.map(source), ...lspEditing, source('indentation'),
      source('references'), source('queries'), ...lispServer];
  }
  if (!Object.hasOwn(pins, kind)) throw new Error('Specify an editor library (swank, slynk or lsp).');
  return readEditorManifest(`editor/${kind}.txt`, units);
}

export function readEditorManifest(file, units, prefix = '') {
  const files = fs.readFileSync(path.join(root, file), 'utf8').trim().split(/\r?\n/u);
  for (const name of files) {
    if (!/^(?:[\w-]+\/)*[\w-]+\.lisp$/u.test(name))
      throw new Error(`Invalid editor source in ${file}: ${name}`);
    units.push(prefix + name);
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

// A frontend can supply generated units or override guest filenames.
export function editorSources(kind, files = manifest(kind), prepare = file => '/' + file) {
  const work = fs.mkdtempSync(path.join(tmpdir(), 'miricl-editor-'));
  try {
    const sources = new Map();
    if (Object.hasOwn(pins, kind))
      sources.set('/editor/version.txt', Buffer.from(copyClient(kind, files, work)));
    const names = [`miricl-${kind}-build`];
    for (const file of files) {
      const source = path.join(file.startsWith('vendor/') ? work : root, file);
      const target = prepare(file, sources, work);
      if (!sources.has(target)) sources.set(target, fs.readFileSync(source));
      names.push(target);
    }
    sources.set('/editor/manifest.txt', Buffer.from(names.join('\n') + '\n'));
    return sources;
  } finally {
    fs.rmSync(work, {recursive: true, force: true});
  }
}

export function buildEditor(kind, image = path.join(root, 'miricl.wasm'),
                            output = path.join(root, `miricl-${kind}.wasm`), asdf) {
  return compileEditor(editorSources(kind), image, output, asdf);
}

export async function compileEditor(sources, image, output, asdf = path.join(root, 'miricl-asdf.wasm')) {
  output = path.resolve(output);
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

export async function runEditorBuild(build) {
  try {
    await build(...process.argv.slice(2));
  } catch (error) {
    if (error.output) console.error(error.output);
    console.error(`Editor library build failed: ${error.message}`);
    if (error.backtrace) console.error(error.backtrace);
    process.exitCode = 1;
  }
}

if (import.meta.main) await runEditorBuild(buildEditor);
