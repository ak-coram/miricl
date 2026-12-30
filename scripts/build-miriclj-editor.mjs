// node scripts/build-miriclj-editor.mjs nrepl|lsp [image] [output] [asdf]
// node scripts/build-miriclj-editor.mjs split [runtime-directory]
import fs from 'node:fs';
import path from 'node:path';
import {compileEditor, editorSources, lspEditing, readEditorManifest, runEditorBuild,
  streamDependencies, utf8} from './build-editor.mjs';
import {editorAssets, editorLayout, splitEditors} from './editor-images.mjs';
import {kondoSources} from '../editor/lsp/kondo/sources.mjs';

const root = path.resolve(import.meta.dirname, '..');
const kondoManifest = 'editor/lsp/kondo/sources.txt';

function dependencies(kind) {
  return {utf8, definition_info: 'miriclj/definition-info.lisp',
    ...kind === 'nrepl' ? streamDependencies : {}};
}

function manifest(kind) {
  const units = Object.values(dependencies(kind));
  if (kind === 'nrepl')
    return readEditorManifest('miriclj/nrepl/manifest.txt', units, 'miriclj/nrepl/');
  if (kind !== 'lsp') throw Error('Specify a miriclj editor library (nrepl or lsp).');
  const source = name => 'editor/lsp/clojure/' + name + '.lisp';
  const rule = name => 'editor/lsp/kondo/' + name + '.lisp';
  return [...units, source('documents'), source('syntax'), source('symbols'), rule('cursor'),
    kondoManifest, rule('diagnostics'), rule('analysis'), rule('namespaces'),
    source('project'), ...lspEditing, source('references'), source('indentation'),
    source('queries'), source('protocol'), source('transport'), 'editor/lsp/sources.lisp'];
}

function prepare(file, sources, work) {
  const target = '/' + file.replace(/^miriclj\/nrepl\//u, 'editor/nrepl/');
  if (file === kondoManifest) {
    sources.set('/editor/compiler.lisp', fs.readFileSync(path.join(root, 'editor/lsp/kondo/build.lisp')));
    const clj = kondoSources(work);
    for (const [name, bytes] of clj) sources.set(name, bytes);
    sources.set(target, Buffer.from([...clj.keys()].join('\n') + '\n'));
    sources.set('/miriclj/load-core.lisp', fs.readFileSync(path.join(root, 'miriclj/load-core.lisp')));
  }
  return target;
}

function build(kind, image = path.join(root, 'build/miriclj/miriclj-image.wasm'),
               output = path.join(root, `miriclj-${kind}.wasm`), asdf) {
  const sources = editorSources(kind === 'lsp' ? 'clj-lsp' : kind, manifest(kind), prepare);
  return compileEditor(sources, image, output, asdf);
}

const layout = () => editorLayout(['nrepl', 'lsp'], dependencies, manifest);

export function miricljEditorAssets(runtime) {
  return editorAssets(runtime, 'miriclj', layout());
}

if (import.meta.main) {
  if (process.argv[2] === 'split') await splitEditors(process.argv[3] ?? '.', 'miriclj', layout());
  else await runEditorBuild(build);
}
