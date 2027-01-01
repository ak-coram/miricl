// node scripts/build-miriel-editor.mjs lsp [image] [output] [asdf]
// node scripts/build-miriel-editor.mjs split [runtime-directory]
import path from 'node:path';
import {compileEditor, editorSources, lispServer, lspEditing, runEditorBuild, utf8} from './build-editor.mjs';
import {editorAssets, editorLayout, splitEditors} from './editor-images.mjs';

const root = path.resolve(import.meta.dirname, '..');
export const elispServer = [
  'editor/lsp/common-lisp/documents.lisp', 'editor/lsp/common-lisp/syntax.lisp',
  'editor/lsp/elisp/scanner.lisp', ...lspEditing, 'editor/lsp/elisp/indentation.lisp',
  'editor/lsp/elisp/analysis.lisp', 'editor/lsp/elisp/queries.lisp', ...lispServer,
];
const files = [utf8, ...elispServer];
const layout = editorLayout(['lsp'], () => ({utf8}), () => files);

function build(kind, image = path.join(root, 'build/miriel/site/miriel.wasm'),
               output = path.join(root, 'miriel-lsp.wasm'), asdf) {
  if (kind !== 'lsp') throw Error('Specify the miriel editor library (lsp).');
  return compileEditor(editorSources('elisp-lsp', files), image, output, asdf);
}

export function mirielEditorAssets(runtime) {
  return editorAssets(runtime, 'miriel', layout);
}

if (import.meta.main) {
  if (process.argv[2] === 'split') await splitEditors(process.argv[3] ?? '.', 'miriel', layout);
  else await runEditorBuild(build);
}
