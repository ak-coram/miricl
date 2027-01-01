// Bundle one application image, its matching Elisp LSP and its MCP endpoints.
import {readFile} from 'node:fs/promises';
import path from 'node:path';
import {writeLauncher} from './build-launcher.mjs';
import {mirielEditorAssets} from './build-miriel-editor.mjs';
import {extractComponentCore} from './miricl-loader.mjs';
import {bundle} from './build-adapter.mjs';

const [runtime = '.', site = 'build/miriel/site', output = 'build/launchers'] = process.argv.slice(2);
const read = file => readFile(path.join(site, file));
const notices = await Promise.all(['LICENSE', 'DEPENDENCY-LICENSES.txt'].map(read));
const component = await readFile(path.join(runtime, 'miricl-repl.wasm'));
await writeLauncher(output, 'miriel', {
  main: await bundle('../miriel/launcher.mjs', {node: true}),
  project: await readFile(new URL('../miriel/project.lisp', import.meta.url)),
  language: Buffer.from('miriel'),
  lint: Buffer.from(JSON.stringify({languageId: 'elisp', extensions: ['.el']})),
  ...await mirielEditorAssets(site),
  image: await read('miriel.wasm'),
  bridge: extractComponentCore(component, 'miricl.repl-bridge'),
}, notices.join('\n\n'), path.join(site, 'miriel.wasm.gz'));
